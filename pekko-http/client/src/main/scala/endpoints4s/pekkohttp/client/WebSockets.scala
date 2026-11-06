package endpoints4s.pekkohttp.client

import endpoints4s.algebra.Documentation
import endpoints4s.{Invalid, PartialInvariantFunctor, Tupler, Valid, Validated, algebra}
import org.apache.pekko.actor.ClassicActorSystemProvider
import org.apache.pekko.http.scaladsl.Http
import org.apache.pekko.http.scaladsl.model.{HttpHeader, Uri}
import org.apache.pekko.http.scaladsl.model.ws.{
  BinaryMessage,
  InvalidUpgradeResponse,
  Message,
  TextMessage,
  ValidUpgrade,
  WebSocketRequest,
  WebSocketUpgradeResponse
}
import org.apache.pekko.stream.KillSwitches
import org.apache.pekko.stream.scaladsl.{Flow, Sink}
import org.apache.pekko.util.ByteString

import scala.concurrent.Future
import scala.util.control.NonFatal

/** Settings of the WebSocket client.
  *
  * @param baseUri  Base of the URI of the service that implements the WebSocket endpoints
  *                 (e.g. "ws://foo.com")
  * @param executor Opens the WebSocket connections
  */
final case class WebSocketSettings(
    baseUri: Uri,
    executor: PekkoHttpWebSocketExecutor
)

/** Opens WebSocket connections */
trait PekkoHttpWebSocketExecutor {
  def apply[M](
      request: WebSocketRequest,
      flow: Flow[Message, Message, M]
  ): (Future[WebSocketUpgradeResponse], M)
}

object PekkoHttpWebSocketExecutor {

  /** Opens WebSocket connections with `Http().singleWebSocketRequest` */
  def default(implicit system: ClassicActorSystemProvider): PekkoHttpWebSocketExecutor =
    new PekkoHttpWebSocketExecutor {
      def apply[M](
          request: WebSocketRequest,
          flow: Flow[Message, Message, M]
      ): (Future[WebSocketUpgradeResponse], M) =
        Http().singleWebSocketRequest(request, flow)
    }
}

/** Failure of the opening handshake of a WebSocket connection
  *
  * @param message Description of the failure
  * @param cause   Underlying error, if any
  */
class WebSocketHandshakeException(message: String, cause: Throwable = null)
    extends Exception(s"WebSocket opening handshake failed: $message", cause)

/** Failure to decode a message sent by the server
  *
  * @param errors Decoding errors
  */
class WebSocketMessageDecodingException(val errors: Seq[String])
    extends Exception(s"Invalid WebSocket message: ${errors.mkString(". ")}")

/** Opening handshake request
  *
  * @param uri          URI (path and query string) of the request, relative to the base URI
  * @param headers      Headers of the request
  * @param subprotocols Subprotocols offered by the client
  */
final case class WebSocketHandshakeRequestParts(
    uri: String,
    headers: List[HttpHeader],
    subprotocols: Seq[String]
)

/** Interpreter for the [[algebra.WebSockets]] algebra in the [[endpoints4s.pekkohttp.client]]
  * family.
  *
  * Connecting to a WebSocket endpoint requires a `Flow` that transforms the messages sent by
  * the server into messages sent by the client:
  *
  * {{{
  *   val (handshake, done) =
  *     chat("general", Flow.fromSinkAndSourceMat(Sink.foreach(println), Source.single("Hello"))(Keep.left))
  * }}}
  *
  * The connection is closed when the flow completes or fails. If a message sent by the server
  * can not be decoded, the stream of messages received by the flow fails with a
  * [[WebSocketMessageDecodingException]].
  *
  * Rejections of the opening handshake (see `addWebSocketHandshakeResponseRejection`) are
  * decoded from the status code and the headers of the response that rejects the opening
  * handshake. Pekko HTTP does not expose the body of that response, so its entity is decoded
  * as empty. If a rejection can not be decoded, the handshake fails with a
  * [[WebSocketHandshakeException]].
  *
  * @note Pekko HTTP fails the connection if the server selects a subprotocol that was not
  *       offered, or if the client offered subprotocols and the server selected none.
  * @group interpreters
  */
trait WebSockets extends algebra.WebSockets with EndpointsWithCustomErrors {

  def webSocketSettings: WebSocketSettings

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

  /** Encodes values of type `A` into the subprotocols offered by the client */
  trait WebSocketOfferedSubprotocols[A] {
    def encode(a: A): Seq[String]
  }

  implicit lazy val webSocketOfferedSubprotocolsPartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketOfferedSubprotocols] =
    new PartialInvariantFunctor[WebSocketOfferedSubprotocols] {
      def xmapPartial[A, B](
          fa: WebSocketOfferedSubprotocols[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketOfferedSubprotocols[B] =
        b => fa.encode(g(b))
    }

  def offeredSubprotocols(docs: Documentation = None): WebSocketOfferedSubprotocols[Seq[String]] =
    offered => offered

  /** Decodes values of type `A` from the subprotocol selected by the server */
  trait WebSocketSelectedSubprotocol[A] {
    def decode(selected: Option[String]): Validated[A]
  }

  implicit lazy val webSocketSelectedSubprotocolPartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketSelectedSubprotocol] =
    new PartialInvariantFunctor[WebSocketSelectedSubprotocol] {
      def xmapPartial[A, B](
          fa: WebSocketSelectedSubprotocol[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketSelectedSubprotocol[B] =
        selected => fa.decode(selected).flatMap(f)
    }

  def selectedSubprotocol(
      docs: Documentation = None
  ): WebSocketSelectedSubprotocol[Option[String]] =
    selected => Valid(selected)

  /** Encodes values of type `A` into an opening handshake request */
  trait WebSocketHandshakeRequest[A] {
    def encode(a: A): WebSocketHandshakeRequestParts
  }

  def webSocketHandshakeRequest[A](url: Url[A]): WebSocketHandshakeRequest[A] =
    a => WebSocketHandshakeRequestParts(url.encode(a), Nil, Nil)

  def addWebSocketHandshakeRequestSubprotocols[A, P](
      request: WebSocketHandshakeRequest[A],
      subprotocols: WebSocketOfferedSubprotocols[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeRequest[tupler.Out] =
    new WebSocketHandshakeRequest[tupler.Out] {
      def encode(out: tupler.Out): WebSocketHandshakeRequestParts = {
        val (a, p) = tupler.unapply(out)
        val parts = request.encode(a)
        parts.copy(subprotocols = parts.subprotocols ++ subprotocols.encode(p))
      }
    }

  /** Decodes values of type `A` from the opening handshake response */
  trait WebSocketHandshakeResponse[A] {

    /** Decodes the response of an accepted opening handshake */
    def decode(upgrade: ValidUpgrade): Validated[A]

    /** Decodes the response of a rejected opening handshake, if it is a rejection of this
      * endpoint
      */
    def decodeRejection(
        status: StatusCode,
        headers: scala.collection.immutable.Seq[HttpHeader]
    ): Option[ResponseEntity[A]] = None
  }

  lazy val webSocketHandshakeResponse: WebSocketHandshakeResponse[Unit] = _ => Valid(())

  def addWebSocketHandshakeResponseSubprotocol[A, P](
      response: WebSocketHandshakeResponse[A],
      subprotocol: WebSocketSelectedSubprotocol[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeResponse[tupler.Out] =
    new WebSocketHandshakeResponse[tupler.Out] {
      def decode(upgrade: ValidUpgrade): Validated[tupler.Out] =
        response.decode(upgrade).zip(subprotocol.decode(upgrade.chosenSubprotocol))
    }

  def addWebSocketHandshakeResponseRejection[A, R](
      response: WebSocketHandshakeResponse[A],
      rejection: Response[R]
  ): WebSocketHandshakeResponse[Either[R, A]] =
    new WebSocketHandshakeResponse[Either[R, A]] {
      def decode(upgrade: ValidUpgrade): Validated[Either[R, A]] =
        response.decode(upgrade).map(Right(_))
      override def decodeRejection(
          status: StatusCode,
          headers: scala.collection.immutable.Seq[HttpHeader]
      ): Option[ResponseEntity[Either[R, A]]] =
        rejection(status, headers)
          .map(mapResponseEntity(_)(Left(_): Either[R, A]))
          .orElse(
            response
              .decodeRejection(status, headers)
              .map(mapResponseEntity(_)(Right(_): Either[R, A]))
          )
    }

  /** @param request  Encodes the opening handshake request
    * @param response Decodes the opening handshake response
    */
  class WebSocketEndpoint[A, B, C, S](
      val request: WebSocketHandshakeRequest[A],
      val response: WebSocketHandshakeResponse[B],
      val clientMessage: WebSocketMessage[C],
      val serverMessage: WebSocketMessage[S]
  ) {

    /** Opens a connection to this WebSocket endpoint.
      *
      * @param a    Information carried by the opening handshake request
      * @param flow Flow handling the connection: it transforms the messages sent by the server
      *             into messages sent by the client
      * @return A `Future` that completes with the information carried by the opening
      *         handshake response once the opening handshake succeeded (or fails with a
      *         [[WebSocketHandshakeException]], in which case the connection is closed), and
      *         the materialized value of the `flow`
      */
    def apply[M](a: A, flow: Flow[S, C, M]): (Future[B], M) = {
      val parts = request.encode(a)
      val uri = Uri(webSocketSettings.baseUri.toString.stripSuffix("/") + parts.uri)
      // Used to close the connection when the selected subprotocol can not be decoded
      val killSwitch = KillSwitches.shared("endpoints4s-websocket-handshake")
      val (upgrade, m) =
        webSocketSettings.executor(
          WebSocketRequest(uri, parts.headers, parts.subprotocols.toList),
          Flow[Message]
            .via(killSwitch.flow)
            .viaMat(messagesFlow(flow))((_, m) => m)
            .via(killSwitch.flow)
        )
      val handshake = upgrade.flatMap {
        case valid: ValidUpgrade =>
          response.decode(valid) match {
            case Valid(b) => Future.successful(b)
            case Invalid(errors) =>
              val exception = new WebSocketHandshakeException(errors.mkString(". "))
              killSwitch.abort(exception)
              Future.failed(exception)
          }
        case invalid: InvalidUpgradeResponse =>
          val httpResponse = invalid.response
          response.decodeRejection(httpResponse.status, httpResponse.headers) match {
            case Some(rejection) =>
              rejection(httpResponse.entity)
                .flatMap(futureFromEither)
                .recoverWith { case NonFatal(error) =>
                  Future.failed(
                    new WebSocketHandshakeException(
                      s"the rejection (status ${httpResponse.status}) can not be decoded: ${error.getMessage}",
                      error
                    )
                  )
                }
            case None =>
              httpResponse.discardEntityBytes()
              Future.failed(
                new WebSocketHandshakeException(s"status ${httpResponse.status}: ${invalid.cause}")
              )
          }
      }
      (handshake, m)
    }

    private def messagesFlow[M](flow: Flow[S, C, M]): Flow[Message, Message, M] =
      Flow[Message]
        .mapAsync(1)(toStrict)
        .map { message =>
          serverMessage.decode(message) match {
            case Valid(s)        => s
            case Invalid(errors) => throw new WebSocketMessageDecodingException(errors)
          }
        }
        .viaMat(flow)((_, m) => m)
        .map(clientMessage.encode)
  }

  private def toStrict(message: Message): Future[Message] =
    message match {
      case text: TextMessage.Strict     => Future.successful(text)
      case binary: BinaryMessage.Strict => Future.successful(binary)
      case text: TextMessage =>
        text.textStream.runWith(Sink.fold("")(_ + _)).map(TextMessage.Strict(_))
      case binary: BinaryMessage =>
        binary.dataStream
          .runWith(Sink.fold(ByteString.empty)(_ ++ _))
          .map(BinaryMessage.Strict(_))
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
  * [[endpoints4s.pekkohttp.client]] family.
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
    new WebSocketHandshakeRequest[tupler.Out] {
      def encode(out: tupler.Out): WebSocketHandshakeRequestParts = {
        val (a, h) = tupler.unapply(out)
        val parts = request.encode(a)
        parts.copy(headers = headers(h, parts.headers))
      }
    }

  def addWebSocketHandshakeResponseHeaders[A, H](
      response: WebSocketHandshakeResponse[A],
      headers: ResponseHeaders[H]
  )(implicit tupler: Tupler[A, H]): WebSocketHandshakeResponse[tupler.Out] =
    new WebSocketHandshakeResponse[tupler.Out] {
      def decode(upgrade: ValidUpgrade): Validated[tupler.Out] =
        response.decode(upgrade).zip(headers(upgrade.response.headers))
    }

}

/** Interpreter for the [[algebra.JsonWebSocketMessages]] algebra in the [[endpoints4s.pekkohttp.client]] family.
  *
  * Requires a JSON entities interpreter (e.g., `JsonEntitiesFromSchemas`) to be mixed in.
  *
  * @group interpreters
  */
trait JsonWebSocketMessages extends algebra.JsonWebSocketMessagesFromCodecs with WebSockets
