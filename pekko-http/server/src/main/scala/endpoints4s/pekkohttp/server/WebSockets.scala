package endpoints4s.pekkohttp.server

import endpoints4s.algebra.Documentation
import endpoints4s.{Invalid, PartialInvariantFunctor, Tupler, Valid, Validated, algebra}
import org.apache.pekko.http.scaladsl.model.{HttpHeader, HttpRequest}
import org.apache.pekko.http.scaladsl.model.headers.RawHeader
import org.apache.pekko.http.scaladsl.model.ws.{BinaryMessage, Message, TextMessage}
import org.apache.pekko.http.scaladsl.server.{Directives, Route}
import org.apache.pekko.stream.Materializer
import org.apache.pekko.NotUsed
import org.apache.pekko.stream.scaladsl.{Flow, Sink, Source}
import org.apache.pekko.util.ByteString

import scala.annotation.implicitNotFound
import scala.concurrent.{ExecutionContext, Future}
import scala.util.{Failure, Success}

/** Evidence that the opening handshake response of a WebSocket endpoint carries no
  * information (its type is `Unit`), so that the endpoint can be implemented without
  * providing that information.
  */
@implicitNotFound(
  "The opening handshake response of this WebSocket endpoint carries information of type ${B} (e.g., a selected subprotocol), so it must be implemented with `implementedWithHandshake`, which also returns that information."
)
sealed trait EmptyWebSocketHandshakeResponse[B] {
  def value: B
}

object EmptyWebSocketHandshakeResponse {
  implicit val unit: EmptyWebSocketHandshakeResponse[Unit] =
    new EmptyWebSocketHandshakeResponse[Unit] {
      def value: Unit = ()
    }
}

/** Interpreter for the [[algebra.WebSockets]] algebra in the [[endpoints4s.pekkohttp.server]] family.
  *
  * WebSocket endpoints are implemented by a `Flow` that transforms the messages sent by the
  * client into messages sent by the server:
  *
  * {{{
  *   val route: Route =
  *     chat.implementedBy(room => Flow[String].map(message => room + ": " + message))
  * }}}
  *
  * Endpoints whose opening handshake response carries information (e.g., a selected
  * subprotocol) are implemented with `implementedWithHandshake`, which also returns that
  * information:
  *
  * {{{
  *   val route: Route =
  *     versionedChat.implementedWithHandshake(offered => (offered.headOption, Flow[String]))
  * }}}
  *
  * Implementations can read the parts of the opening handshake request that are not described
  * by the endpoint (e.g., the `Cookie` or `Origin` headers that web browsers send implicitly)
  * by wrapping the route in Pekko HTTP directives:
  *
  * {{{
  *   val route: Route =
  *     extractRequest { request =>
  *       val origin = request.headers.find(_.is("origin")).map(_.value())
  *       chat.implementedBy(room => Flow[String].map(message => room + ": " + message + " (from " + origin + ")"))
  *     }
  * }}}
  *
  * The connection is closed when the flow completes or fails. If a message sent by the
  * client can not be decoded, [[handleWebSocketMessageDecodingError]] is called, and the stream of
  * messages received by the flow is completed.
  *
  * @group interpreters
  */
trait WebSockets extends algebra.WebSockets with EndpointsWithCustomErrors {

  /** Called when a message sent by the client can not be decoded, before the stream of
    * messages received by the implementation of the endpoint is completed.
    *
    * Does nothing by default. Override it to, e.g., log the errors.
    *
    * @note The connection is then closed with the status code 1000 (normal closure) when the
    *       implementation completes its stream of messages: Pekko HTTP does not let WebSocket
    *       handlers close the connection with the status code 1007 (invalid data).
    */
  def handleWebSocketMessageDecodingError(invalid: Invalid): Unit = ()

  /** Decodes values of type `A` from strict messages (`TextMessage.Strict` or
    * `BinaryMessage.Strict`), and encodes them into messages.
    */
  trait WebSocketMessage[A] {
    def decode(message: Message): Validated[A]
    def encode(a: A): Message
  }

  implicit lazy val webSocketMessagePartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketMessage] =
    new PartialInvariantFunctor[WebSocketMessage] {
      def xmapPartial[A, B](
          fa: WebSocketMessage[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketMessage[B] =
        new WebSocketMessage[B] {
          def decode(message: Message): Validated[B] = fa.decode(message).flatMap(f)
          def encode(b: B): Message = fa.encode(g(b))
        }
    }

  lazy val textWebSocketMessage: WebSocketMessage[String] =
    new WebSocketMessage[String] {
      def decode(message: Message): Validated[String] =
        message match {
          case TextMessage.Strict(text) => Valid(text)
          case _                        => Invalid("Expected a text message")
        }
      def encode(text: String): Message = TextMessage(text)
    }

  lazy val binaryWebSocketMessage: WebSocketMessage[Array[Byte]] =
    new WebSocketMessage[Array[Byte]] {
      def decode(message: Message): Validated[Array[Byte]] =
        message match {
          case BinaryMessage.Strict(bytes) => Valid(bytes.toArray)
          case _                           => Invalid("Expected a binary message")
        }
      def encode(bytes: Array[Byte]): Message = BinaryMessage(ByteString(bytes))
    }

  /** Decodes values of type `A` from the subprotocols offered by the client.
    *
    * The subprotocols are taken from all the `Sec-WebSocket-Protocol` headers of the opening
    * handshake request, in order.
    */
  trait WebSocketOfferedSubprotocols[A] {
    def decode(offered: Seq[String]): Validated[A]
  }

  implicit lazy val webSocketOfferedSubprotocolsPartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketOfferedSubprotocols] =
    new PartialInvariantFunctor[WebSocketOfferedSubprotocols] {
      def xmapPartial[A, B](
          fa: WebSocketOfferedSubprotocols[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketOfferedSubprotocols[B] =
        offered => fa.decode(offered).flatMap(f)
    }

  def offeredSubprotocols(docs: Documentation = None): WebSocketOfferedSubprotocols[Seq[String]] =
    offered => Valid(offered)

  /** Encodes values of type `A` into the subprotocol selected by the server (no
    * subprotocol is selected if the encoded value is `None`).
    *
    * The selected subprotocol is sent as is, even if it was not offered by the client.
    */
  trait WebSocketSelectedSubprotocol[A] {
    def encode(a: A): Option[String]
  }

  implicit lazy val webSocketSelectedSubprotocolPartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketSelectedSubprotocol] =
    new PartialInvariantFunctor[WebSocketSelectedSubprotocol] {
      def xmapPartial[A, B](
          fa: WebSocketSelectedSubprotocol[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketSelectedSubprotocol[B] =
        b => fa.encode(g(b))
    }

  def selectedSubprotocol(
      docs: Documentation = None
  ): WebSocketSelectedSubprotocol[Option[String]] =
    selected => selected

  /** Decodes the opening handshake request (URL, headers, and offered subprotocols) */
  class WebSocketHandshakeRequest[A](val request: Request[A])

  def webSocketHandshakeRequest[A](url: Url[A]): WebSocketHandshakeRequest[A] =
    new WebSocketHandshakeRequest(
      request(Get, url, emptyRequest, None, emptyRequestHeaders)(
        Tupler.rightUnit[A],
        Tupler.rightUnit[A]
      )
    )

  def addWebSocketHandshakeRequestSubprotocols[A, P](
      request: WebSocketHandshakeRequest[A],
      subprotocols: WebSocketOfferedSubprotocols[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeRequest[tupler.Out] = {
    val offeredHeaders: RequestHeaders[P] =
      httpRequest => subprotocols.decode(requestedSubprotocols(httpRequest))
    new WebSocketHandshakeRequest(addRequestHeaders(request.request, offeredHeaders)(tupler))
  }

  /** The subprotocols offered in all the `Sec-WebSocket-Protocol` headers of the request */
  private def requestedSubprotocols(httpRequest: HttpRequest): Seq[String] =
    httpRequest.headers
      .filter(_.lowercaseName() == "sec-websocket-protocol")
      .flatMap(_.value().split(',').map(_.trim).filter(_.nonEmpty))

  /** Encodes values of type `A` into the opening handshake response: either a route that
    * rejects the opening handshake, or the headers of the response that accepts it
    */
  trait WebSocketHandshakeResponse[A] {
    def encode(a: A): Either[Route, List[HttpHeader]]
  }

  lazy val webSocketHandshakeResponse: WebSocketHandshakeResponse[Unit] = _ => Right(Nil)

  def addWebSocketHandshakeResponseSubprotocol[A, P](
      response: WebSocketHandshakeResponse[A],
      subprotocol: WebSocketSelectedSubprotocol[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeResponse[tupler.Out] =
    new WebSocketHandshakeResponse[tupler.Out] {
      def encode(out: tupler.Out): Either[Route, List[HttpHeader]] = {
        val (a, p) = tupler.unapply(out)
        // Pekko HTTP rejects selected subprotocols that were not offered in the first
        // `Sec-WebSocket-Protocol` header, so the header is added explicitly
        response
          .encode(a)
          .map(_ ++ subprotocol.encode(p).map(RawHeader("Sec-WebSocket-Protocol", _)))
      }
    }

  def addWebSocketHandshakeResponseRejection[A, R](
      response: WebSocketHandshakeResponse[A],
      rejection: Response[R]
  ): WebSocketHandshakeResponse[Either[R, A]] =
    new WebSocketHandshakeResponse[Either[R, A]] {
      def encode(rejectionOrA: Either[R, A]): Either[Route, List[HttpHeader]] =
        rejectionOrA match {
          case Left(r)  => Left(rejection(r))
          case Right(a) => response.encode(a)
        }
    }

  // Never materialized, since the opening handshake is rejected
  private lazy val rejectedHandshakeFlow: Flow[Any, Nothing, NotUsed] =
    Flow.fromSinkAndSource(Sink.ignore, Source.empty)

  /** @param request  Opening handshake request
    * @param response Opening handshake response
    */
  class WebSocketEndpoint[A, B, C, S](
      val request: WebSocketHandshakeRequest[A],
      val response: WebSocketHandshakeResponse[B],
      val clientMessage: WebSocketMessage[C],
      val serverMessage: WebSocketMessage[S]
  ) {

    /** @return A Pekko HTTP `Route` for this endpoint
      * @param implementation Function that returns the `Flow` handling the WebSocket
      *                       connection, given the `A` value carried by the opening handshake
      *                       request.
      */
    def implementedBy(implementation: A => Flow[C, S, Any])(implicit
        empty: EmptyWebSocketHandshakeResponse[B]
    ): Route =
      implementedWithHandshake(a => (empty.value, implementation(a)))

    /** @return A Pekko HTTP `Route` for this endpoint
      * @param implementation Asynchronous function that returns the `Flow` handling the
      *                       WebSocket connection, given the `A` value carried by the opening
      *                       handshake request. If the `Future` fails, the opening handshake is
      *                       rejected with a server error.
      */
    def implementedByAsync(
        implementation: A => Future[Flow[C, S, Any]]
    )(implicit empty: EmptyWebSocketHandshakeResponse[B]): Route =
      implementedWithHandshakeAsync(a =>
        implementation(a).map(flow => (empty.value, flow))(sameThread)
      )

    /** @return A Pekko HTTP `Route` for this endpoint
      * @param implementation Function that returns the `B` value carried by the opening
      *                       handshake response and the `Flow` handling the WebSocket
      *                       connection, given the `A` value carried by the opening handshake
      *                       request.
      */
    def implementedWithHandshake(implementation: A => (B, Flow[C, S, Any])): Route =
      implementedWithHandshakeAsync(a => Future.successful(implementation(a)))

    /** @return A Pekko HTTP `Route` for this endpoint
      * @param implementation Asynchronous function that returns the `B` value carried by the
      *                       opening handshake response and the `Flow` handling the WebSocket
      *                       connection, given the `A` value carried by the opening handshake
      *                       request. If the `Future` fails, the opening handshake is rejected
      *                       with a server error.
      */
    def implementedWithHandshakeAsync(
        implementation: A => Future[(B, Flow[C, S, Any])]
    ): Route =
      Directives.handleExceptions(endpointsExceptionHandler) {
        request.request.directive { a =>
          Directives.extractWebSocketUpgrade { upgrade =>
            Directives.extractMaterializer { implicit materializer =>
              Directives.onComplete(implementation(a)) {
                case Success((b, flow)) =>
                  response.encode(b) match {
                    case Left(rejection) => rejection
                    case Right(headers) =>
                      Directives.complete(
                        upgrade.handleMessages(messagesFlow(flow)).mapHeaders(_ ++ headers)
                      )
                  }
                case Failure(exn) => throw exn
              }
            }
          }
        }
      }

    private def messagesFlow(
        flow: Flow[C, S, Any]
    )(implicit materializer: Materializer): Flow[Message, Message, Any] =
      Flow[Message]
        .mapAsync(1)(toStrict)
        .map { message =>
          val decoded = clientMessage.decode(message)
          decoded match {
            case invalid: Invalid => handleWebSocketMessageDecodingError(invalid)
            case _                => ()
          }
          decoded
        }
        .takeWhile(_.isInstanceOf[Valid[_]])
        .collect { case Valid(c) => c }
        .via(flow)
        .map(serverMessage.encode)
  }

  private def toStrict(message: Message)(implicit materializer: Materializer): Future[Message] =
    message match {
      case text: TextMessage.Strict     => Future.successful(text)
      case binary: BinaryMessage.Strict => Future.successful(binary)
      case text: TextMessage =>
        text.textStream
          .runWith(Sink.fold("")(_ + _))
          .map(TextMessage.Strict(_))(materializer.executionContext)
      case binary: BinaryMessage =>
        binary.dataStream
          .runWith(Sink.fold(ByteString.empty)(_ ++ _))
          .map(BinaryMessage.Strict(_))(materializer.executionContext)
    }

  private lazy val sameThread: ExecutionContext =
    new ExecutionContext {
      def execute(runnable: Runnable): Unit = runnable.run()
      def reportFailure(cause: Throwable): Unit = ()
    }

  object WebSocketEndpoint {

    /** Extension methods for WebSocket endpoints whose opening handshake can be rejected
      * (see [[addWebSocketHandshakeResponseRejection]])
      */
    implicit final class RejectableWebSocketEndpointOps[A, R, B, C, S](
        endpoint: WebSocketEndpoint[A, Either[R, B], C, S]
    ) {

      /** @return A Pekko HTTP `Route` for this endpoint
        * @param implementation Function that, given the `A` value carried by the opening
        *                       handshake request, either rejects the opening handshake with
        *                       `Left(r)`, or accepts it with `Right((b, flow))`, where `b` is
        *                       the information carried by the opening handshake response, and
        *                       `flow` handles the WebSocket connection.
        */
      def implementedWithRejection(
          implementation: A => Either[R, (B, Flow[C, S, Any])]
      ): Route =
        implementedWithRejectionAsync(a => Future.successful(implementation(a)))

      /** @return A Pekko HTTP `Route` for this endpoint
        * @param implementation Asynchronous version of the implementation taken by
        *                       [[implementedWithRejection]]. If the `Future` fails, the opening
        *                       handshake is rejected with a server error.
        */
      def implementedWithRejectionAsync(
          implementation: A => Future[Either[R, (B, Flow[C, S, Any])]]
      ): Route =
        endpoint.implementedWithHandshakeAsync { a =>
          implementation(a).map {
            case Left(r)          => (Left(r), rejectedHandshakeFlow): (Either[R, B], Flow[C, S, Any])
            case Right((b, flow)) => (Right(b), flow)
          }(sameThread)
        }
    }
  }

  def webSocketEndpoint[A, B, C, S](
      request: WebSocketHandshakeRequest[A],
      response: WebSocketHandshakeResponse[B],
      clientMessage: WebSocketMessage[C],
      serverMessage: WebSocketMessage[S],
      docs: EndpointDocs = EndpointDocs()
  ): WebSocketEndpoint[A, B, C, S] =
    new WebSocketEndpoint(request, response, clientMessage, serverMessage)

}

/** Interpreter for the [[algebra.WebSocketsWithHandshakeHeaders]] algebra in the
  * [[endpoints4s.pekkohttp.server]] family.
  *
  * @group interpreters
  */
trait WebSocketsWithHandshakeHeaders
    extends algebra.WebSocketsWithHandshakeHeaders
    with WebSockets {

  def addWebSocketHandshakeRequestHeaders[A, H](
      request: WebSocketHandshakeRequest[A],
      headers: RequestHeaders[H]
  )(implicit tupler: Tupler[A, H]): WebSocketHandshakeRequest[tupler.Out] =
    new WebSocketHandshakeRequest(addRequestHeaders(request.request, headers)(tupler))

  def addWebSocketHandshakeResponseHeaders[A, H](
      response: WebSocketHandshakeResponse[A],
      headers: ResponseHeaders[H]
  )(implicit tupler: Tupler[A, H]): WebSocketHandshakeResponse[tupler.Out] =
    new WebSocketHandshakeResponse[tupler.Out] {
      def encode(out: tupler.Out): Either[Route, List[HttpHeader]] = {
        val (a, h) = tupler.unapply(out)
        response.encode(a).map(_ ++ headers(h))
      }
    }

}

/** Interpreter for the [[algebra.JsonWebSocketMessages]] algebra in the [[endpoints4s.pekkohttp.server]] family.
  *
  * Requires a JSON entities interpreter (e.g., `JsonEntitiesFromSchemas`) to be mixed in.
  *
  * @group interpreters
  */
trait JsonWebSocketMessages extends algebra.JsonWebSocketMessagesFromCodecs with WebSockets
