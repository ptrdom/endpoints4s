package endpoints4s.http4s.server

import cats.effect.kernel.Deferred
import cats.implicits._
import endpoints4s.algebra.Documentation
import endpoints4s.{Invalid, PartialInvariantFunctor, Tupler, Valid, Validated, algebra}
import fs2.{Pipe, Stream}
import org.http4s.{Header, Headers}
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.websocket.WebSocketFrame
import org.typelevel.ci._
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets

import scala.annotation.implicitNotFound
import scala.util.control.NonFatal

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

/** Interpreter for the [[algebra.WebSockets]] algebra in the [[endpoints4s.http4s.server]] family.
  *
  * WebSocket endpoints are implemented by a `Pipe` that transforms the messages sent by the
  * client into messages sent by the server. Since http4s WebSocket responses are built by a
  * `WebSocketBuilder2` provided by the server backend, implementing a WebSocket endpoint returns
  * a [[WebSocketRoute]] (a function that takes a `WebSocketBuilder2` and returns a route).
  * [[webSocketRoutesFromEndpoints]] turns several of them into a route, which can be combined
  * with the routes of the other endpoints:
  *
  * {{{
  *   BlazeServerBuilder[IO]
  *     .withHttpWebSocketApp { webSocketBuilder =>
  *       HttpRoutes.of(
  *         routesFromEndpoints(
  *           someEndpoint.implementedBy(...),
  *           webSocketRoutesFromEndpoints(webSocketBuilder)(
  *             chat.implementedBy(room => _.map(message => room + ": " + message)),
  *             notifications.implementedBy(...)
  *           )
  *         )
  *       ).orNotFound
  *     }
  * }}}
  *
  * Endpoints whose opening handshake response carries information (e.g., a selected
  * subprotocol) are implemented with `implementedWithHandshake`, which also returns that
  * information.
  *
  * The connection is closed when the pipe completes or fails. If a message sent by the
  * client can not be decoded, [[handleWebSocketMessageDecodingError]] is called, the stream of
  * messages received by the pipe is completed, and the connection is closed with the status
  * code 1007 (invalid data) once the pipe completes.
  *
  * @group interpreters
  */
trait WebSockets extends algebra.WebSockets with EndpointsWithCustomErrors {

  /** Called when a message sent by the client can not be decoded, before the stream of
    * messages received by the implementation of the endpoint is completed. Once the
    * implementation has completed its stream of messages, the connection is closed with the
    * status code 1007 (invalid data).
    *
    * Does nothing by default. Override it to, e.g., log the errors.
    */
  def handleWebSocketMessageDecodingError(invalid: Invalid): Effect[Unit] = Effect.unit

  /** Route of a WebSocket endpoint, which needs the `WebSocketBuilder2` provided by the
    * server backend (e.g., by `BlazeServerBuilder.withHttpWebSocketApp`)
    */
  type WebSocketRoute = WebSocketBuilder2[Effect] => Http4sRoute

  /** Builds a WebSocket route that depends on the incoming opening handshake request.
    *
    * This gives access to the parts of the request that are not described by the endpoint,
    * such as the headers that web browsers send implicitly (e.g., `Cookie` or `Origin`):
    *
    * {{{
    *   webSocketRouteWithRequest { request =>
    *     val origin = request.headers.get(ci"Origin").map(_.head.value)
    *     chat.implementedBy(room => _.map(message => room + ": " + message + " (from " + origin + ")"))
    *   }
    * }}}
    *
    * @param route Function that returns the WebSocket route handling the given request
    */
  def webSocketRouteWithRequest(route: Http4sRequest => WebSocketRoute): WebSocketRoute =
    webSocketBuilder =>
      Function.unlift((request: Http4sRequest) => route(request)(webSocketBuilder).lift(request))

  /** Builds a route that handles all the given WebSocket `routes`, given the
    * `WebSocketBuilder2` provided by the server backend.
    *
    * The resulting route can be combined with the routes of other endpoints with
    * `routesFromEndpoints`.
    */
  def webSocketRoutesFromEndpoints(
      webSocketBuilder: WebSocketBuilder2[Effect]
  )(routes: WebSocketRoute*): Http4sRoute =
    routesFromEndpoints(routes.map(_(webSocketBuilder)): _*)

  /** Decodes values of type `A` from complete (non-fragmented) `Text` or `Binary` frames, and
    * encodes them into frames.
    */
  trait WebSocketMessage[A] {
    def decode(frame: WebSocketFrame): Validated[A]
    def encode(a: A): WebSocketFrame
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
          def decode(frame: WebSocketFrame): Validated[B] = fa.decode(frame).flatMap(f)
          def encode(b: B): WebSocketFrame = fa.encode(g(b))
        }
    }

  lazy val textWebSocketMessage: WebSocketMessage[String] =
    new WebSocketMessage[String] {
      def decode(frame: WebSocketFrame): Validated[String] =
        frame match {
          case WebSocketFrame.Text(text, _) => Valid(text)
          case _                            => Invalid("Expected a text message")
        }
      def encode(text: String): WebSocketFrame = WebSocketFrame.Text(text)
    }

  lazy val binaryWebSocketMessage: WebSocketMessage[Array[Byte]] =
    new WebSocketMessage[Array[Byte]] {
      def decode(frame: WebSocketFrame): Validated[Array[Byte]] =
        frame match {
          case WebSocketFrame.Binary(bytes, _) => Valid(bytes.toArray)
          case _                               => Invalid("Expected a binary message")
        }
      def encode(bytes: Array[Byte]): WebSocketFrame =
        WebSocketFrame.Binary(ByteVector(bytes))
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
      http4sHeaders => subprotocols.decode(requestedSubprotocols(http4sHeaders))
    new WebSocketHandshakeRequest(addRequestHeaders(request.request, offeredHeaders)(tupler))
  }

  /** The subprotocols offered in all the `Sec-WebSocket-Protocol` headers of the request */
  private def requestedSubprotocols(headers: Headers): Seq[String] =
    headers
      .get(ci"Sec-WebSocket-Protocol")
      .toList
      .flatMap(_.toList)
      .flatMap(_.value.split(',').map(_.trim).filter(_.nonEmpty))

  /** Encodes values of type `A` into the opening handshake response: either a response that
    * rejects the opening handshake, or the headers of the response that accepts it
    */
  trait WebSocketHandshakeResponse[A] {
    def encode(a: A): Either[Http4sResponse, Headers]
  }

  lazy val webSocketHandshakeResponse: WebSocketHandshakeResponse[Unit] = _ => Right(Headers.empty)

  def addWebSocketHandshakeResponseSubprotocol[A, P](
      response: WebSocketHandshakeResponse[A],
      subprotocol: WebSocketSelectedSubprotocol[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeResponse[tupler.Out] =
    new WebSocketHandshakeResponse[tupler.Out] {
      def encode(out: tupler.Out): Either[Http4sResponse, Headers] = {
        val (a, p) = tupler.unapply(out)
        response
          .encode(a)
          .map(
            _ ++ Headers(
              subprotocol.encode(p).map(Header.Raw(ci"Sec-WebSocket-Protocol", _)).toList
            )
          )
      }
    }

  def addWebSocketHandshakeResponseRejection[A, R](
      response: WebSocketHandshakeResponse[A],
      rejection: Response[R]
  ): WebSocketHandshakeResponse[Either[R, A]] =
    new WebSocketHandshakeResponse[Either[R, A]] {
      def encode(rejectionOrA: Either[R, A]): Either[Http4sResponse, Headers] =
        rejectionOrA match {
          case Left(r)  => Left(rejection(r))
          case Right(a) => response.encode(a)
        }
    }

  /** @param request  Opening handshake request
    * @param response Opening handshake response
    */
  class WebSocketEndpoint[A, B, C, S](
      val request: WebSocketHandshakeRequest[A],
      val response: WebSocketHandshakeResponse[B],
      val clientMessage: WebSocketMessage[C],
      val serverMessage: WebSocketMessage[S]
  ) {

    /** @return A function that builds a route for this endpoint, given the
      *         `WebSocketBuilder2` provided by the server backend
      * @param implementation Function that returns the `Pipe` handling the WebSocket
      *                       connection, given the `A` value carried by the opening handshake
      *                       request.
      */
    def implementedBy(
        implementation: A => Pipe[Effect, C, S]
    )(implicit
        empty: EmptyWebSocketHandshakeResponse[B]
    ): WebSocketRoute =
      implementedWithHandshake(a => (empty.value, implementation(a)))

    /** @return A function that builds a route for this endpoint, given the
      *         `WebSocketBuilder2` provided by the server backend
      * @param implementation Effectful function that returns the `Pipe` handling the
      *                       WebSocket connection, given the `A` value carried by the opening
      *                       handshake request. If the effect fails, the opening handshake is
      *                       rejected with a server error.
      */
    def implementedByEffect(
        implementation: A => Effect[Pipe[Effect, C, S]]
    )(implicit
        empty: EmptyWebSocketHandshakeResponse[B]
    ): WebSocketRoute =
      implementedWithHandshakeEffect(implementation(_).map(pipe => (empty.value, pipe)))

    /** @return A function that builds a route for this endpoint, given the
      *         `WebSocketBuilder2` provided by the server backend
      * @param implementation Function that returns the `B` value carried by the opening
      *                       handshake response and the `Pipe` handling the WebSocket
      *                       connection, given the `A` value carried by the opening handshake
      *                       request.
      */
    def implementedWithHandshake(
        implementation: A => (B, Pipe[Effect, C, S])
    ): WebSocketRoute =
      implementedWithHandshakeEffect(implementation(_).pure[Effect])

    /** @return A function that builds a route for this endpoint, given the
      *         `WebSocketBuilder2` provided by the server backend
      * @param implementation Effectful function that returns the `B` value carried by the
      *                       opening handshake response and the `Pipe` handling the WebSocket
      *                       connection, given the `A` value carried by the opening handshake
      *                       request. If the effect fails, the opening handshake is rejected
      *                       with a server error.
      */
    def implementedWithHandshakeEffect(
        implementation: A => Effect[(B, Pipe[Effect, C, S])]
    ): WebSocketRoute = webSocketBuilder => {
      val handler = { (http4sRequest: Http4sRequest) =>
        try {
          request.request
            .matches(http4sRequest)
            .map(_.flatMap {
              case Right(a)            => handshake(implementation, webSocketBuilder, http4sRequest, a)
              case Left(errorResponse) => errorResponse.pure[Effect]
            })
        } catch {
          case NonFatal(t) => Some(handleServerError(http4sRequest, t))
        }
      }
      Function.unlift(handler)
    }

    private def handshake(
        implementation: A => Effect[(B, Pipe[Effect, C, S])],
        webSocketBuilder: WebSocketBuilder2[Effect],
        http4sRequest: Http4sRequest,
        a: A
    ): Effect[Http4sResponse] =
      if (!isWebSocketUpgrade(http4sRequest)) {
        // Do not run the implementation: the server backend answers with the response it
        // sends to requests that are not WebSocket opening handshakes
        webSocketBuilder.build(_ => Stream.empty)
      } else
        Effect
          .catchNonFatal(implementation(a))
          .flatten
          .flatMap { case (b, pipe) =>
            response.encode(b) match {
              case Left(rejection) => rejection.pure[Effect]
              case Right(headers)  => webSocketBuilder.withHeaders(headers).build(framesPipe(pipe))
            }
          }
          .recoverWith { case NonFatal(t) => handleServerError(http4sRequest, t) }

    private def framesPipe(pipe: Pipe[Effect, C, S]): Pipe[Effect, WebSocketFrame, WebSocketFrame] =
      frames =>
        Stream.eval(Deferred[Effect, Invalid]).flatMap { decodingError =>
          val messages =
            frames
              .through(defragment)
              .map(clientMessage.decode)
              .evalTap {
                case invalid: Invalid =>
                  handleWebSocketMessageDecodingError(invalid) >>
                    decodingError.complete(invalid).void
                case _ => Effect.unit
              }
              .takeWhile(_.isInstanceOf[Valid[_]])
              .collect { case Valid(c) => c }
          // Once the implementation has completed its stream of messages, close the connection
          // with the status code 1007 (invalid data) if a message could not be decoded
          messages.through(pipe).map(serverMessage.encode) ++
            Stream.eval(decodingError.tryGet).flatMap {
              case Some(invalid) => Stream.emits(invalidDataCloseFrame(invalid).toList)
              case None          => Stream.empty
            }
        }
  }

  /** Whether the request is a WebSocket opening handshake (its `Upgrade` header contains
    * `websocket`, and its `Connection` header contains `upgrade`)
    */
  private def isWebSocketUpgrade(request: Http4sRequest): Boolean = {
    def containsToken(name: CIString, token: String): Boolean =
      request.headers
        .get(name)
        .exists(_.exists(_.value.split(',').exists(_.trim.equalsIgnoreCase(token))))
    containsToken(ci"Upgrade", "websocket") && containsToken(ci"Connection", "upgrade")
  }

  private def invalidDataCloseFrame(invalid: Invalid): Option[WebSocketFrame] = {
    // The reason of a close frame can not be longer than 123 bytes
    val reason =
      invalid.errors.mkString(". ").foldLeft("") { (reason, char) =>
        val longer = reason + char
        if (longer.getBytes(StandardCharsets.UTF_8).length <= 123) longer else reason
      }
    WebSocketFrame.Close(1007, reason).toOption
  }

  /** Reassembles fragmented messages, and drops control frames */
  private def defragment: Pipe[Effect, WebSocketFrame, WebSocketFrame] =
    _.mapAccumulate(Option.empty[WebSocketFrame]) { (fragments, frame) =>
      (fragments, frame) match {
        case (_, text: WebSocketFrame.Text) if !text.last       => (Some(text), None)
        case (_, binary: WebSocketFrame.Binary) if !binary.last => (Some(binary), None)
        case (_, text: WebSocketFrame.Text)                     => (None, Some(text))
        case (_, binary: WebSocketFrame.Binary)                 => (None, Some(binary))
        case (Some(previous), WebSocketFrame.Continuation(data, last)) =>
          val message = previous match {
            case _: WebSocketFrame.Text => WebSocketFrame.Text(previous.data ++ data, last)
            case _                      => WebSocketFrame.Binary(previous.data ++ data, last)
          }
          if (last) (None, Some(message)) else (Some(message), None)
        case _ => (fragments, None)
      }
    }.collect { case (_, Some(message)) => message }

  object WebSocketEndpoint {

    /** Extension methods for WebSocket endpoints whose opening handshake can be rejected
      * (see [[addWebSocketHandshakeResponseRejection]])
      */
    implicit final class RejectableWebSocketEndpointOps[A, R, B, C, S](
        endpoint: WebSocketEndpoint[A, Either[R, B], C, S]
    ) {

      /** @return A function that builds a route for this endpoint, given the
        *         `WebSocketBuilder2` provided by the server backend
        * @param implementation Function that, given the `A` value carried by the opening
        *                       handshake request, either rejects the opening handshake with
        *                       `Left(r)`, or accepts it with `Right((b, pipe))`, where `b` is
        *                       the information carried by the opening handshake response, and
        *                       `pipe` handles the WebSocket connection.
        */
      def implementedWithRejection(
          implementation: A => Either[R, (B, Pipe[Effect, C, S])]
      ): WebSocketRoute =
        implementedWithRejectionEffect(implementation(_).pure[Effect])

      /** @return A function that builds a route for this endpoint, given the
        *         `WebSocketBuilder2` provided by the server backend
        * @param implementation Effectful version of the implementation taken by
        *                       [[implementedWithRejection]]. If the effect fails, the opening
        *                       handshake is rejected with a server error.
        */
      def implementedWithRejectionEffect(
          implementation: A => Effect[Either[R, (B, Pipe[Effect, C, S])]]
      ): WebSocketRoute =
        endpoint.implementedWithHandshakeEffect { a =>
          implementation(a).map {
            case Left(r) =>
              // Never used, since the opening handshake is rejected
              val rejected: Pipe[Effect, C, S] = _ => Stream.empty
              (Left(r), rejected): (Either[R, B], Pipe[Effect, C, S])
            case Right((b, pipe)) => (Right(b), pipe)
          }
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
  * [[endpoints4s.http4s.server]] family.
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
      def encode(out: tupler.Out): Either[Http4sResponse, Headers] = {
        val (a, h) = tupler.unapply(out)
        response.encode(a).map(_ ++ headers(h))
      }
    }

}

/** Interpreter for the [[algebra.JsonWebSocketMessages]] algebra in the [[endpoints4s.http4s.server]] family.
  *
  * Requires a JSON entities interpreter (e.g., `JsonEntitiesFromSchemas`) to be mixed in.
  *
  * @group interpreters
  */
trait JsonWebSocketMessages extends algebra.JsonWebSocketMessagesFromCodecs with WebSockets
