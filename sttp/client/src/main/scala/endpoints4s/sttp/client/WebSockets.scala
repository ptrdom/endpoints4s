package endpoints4s.sttp.client

import java.net.URI

import endpoints4s.algebra.Documentation
import endpoints4s.{Invalid, PartialInvariantFunctor, Tupler, Valid, Validated, algebra}
import _root_.sttp.capabilities.{WebSockets => SttpWebSockets}
import _root_.sttp.client3.{Response => SResponse, SttpBackend, asWebSocket, basicRequest}
import _root_.sttp.model.{HeaderNames, Headers, Uri => SUri}
import _root_.sttp.monad.MonadError
import _root_.sttp.monad.syntax._
import _root_.sttp.ws.{WebSocket => SttpWebSocket, WebSocketFrame}

import scala.util.control.NonFatal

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

/** Interpreter for the [[algebra.WebSockets]] algebra in the [[endpoints4s.sttp.client]] family.
  *
  * Connecting to a WebSocket endpoint requires a function that uses the opened
  * [[WebSocketConnection]]. The connection is closed when the effect returned by the function
  * completes:
  *
  * {{{
  *   val result: R[String] =
  *     chat("general") { connection =>
  *       connection.send("Hello").flatMap(_ => connection.receive())
  *     }
  * }}}
  *
  * @note Some backends (e.g., the `HttpClient` backends) do not expose the headers of the
  *       opening handshake response, in which case the selected subprotocol is always decoded
  *       from `None`, nor the body of the response of a rejected opening handshake, in which
  *       case rejections are decoded from an empty body.
  * @tparam R The monad wrapping the response. It is defined by the backend
  * @group interpreters
  */
trait WebSockets[R[_]] extends algebra.WebSockets with EndpointsWithCustomErrors[R] {

  /** The backend used to open WebSocket connections. Its base URL is [[host]], where the
    * scheme `http` is replaced with `ws`, and `https` with `wss`.
    */
  def webSocketBackend: SttpBackend[R, SttpWebSockets]

  /** Decodes values of type `A` from complete (non-fragmented) data frames, and encodes them
    * into data frames.
    */
  trait WebSocketMessage[A] {
    def decode(frame: WebSocketFrame.Data[_]): Validated[A]
    def encode(a: A): WebSocketFrame.Data[_]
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
          def decode(frame: WebSocketFrame.Data[_]): Validated[B] = fa.decode(frame).flatMap(f)
          def encode(b: B): WebSocketFrame.Data[_] = fa.encode(g(b))
        }
    }

  lazy val textWebSocketMessage: WebSocketMessage[String] =
    new WebSocketMessage[String] {
      def decode(frame: WebSocketFrame.Data[_]): Validated[String] =
        frame match {
          case WebSocketFrame.Text(text, _, _) => Valid(text)
          case _                               => Invalid("Expected a text message")
        }
      def encode(text: String): WebSocketFrame.Data[_] = WebSocketFrame.text(text)
    }

  lazy val binaryWebSocketMessage: WebSocketMessage[Array[Byte]] =
    new WebSocketMessage[Array[Byte]] {
      def decode(frame: WebSocketFrame.Data[_]): Validated[Array[Byte]] =
        frame match {
          case WebSocketFrame.Binary(bytes, _, _) => Valid(bytes)
          case _                                  => Invalid("Expected a binary message")
        }
      def encode(bytes: Array[Byte]): WebSocketFrame.Data[_] = WebSocketFrame.binary(bytes)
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
    def encode(a: A): SttpRequest
  }

  def webSocketHandshakeRequest[A](url: Url[A]): WebSocketHandshakeRequest[A] = { a =>
    val httpUri = s"$host${url.encode(a)}"
    val uri =
      if (httpUri.startsWith("http://")) "ws://" + httpUri.stripPrefix("http://")
      else if (httpUri.startsWith("https://")) "wss://" + httpUri.stripPrefix("https://")
      else httpUri
    basicRequest.get(SUri(new URI(uri)))
  }

  def addWebSocketHandshakeRequestSubprotocols[A, P](
      request: WebSocketHandshakeRequest[A],
      subprotocols: WebSocketOfferedSubprotocols[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeRequest[tupler.Out] =
    new WebSocketHandshakeRequest[tupler.Out] {
      def encode(out: tupler.Out): SttpRequest = {
        val (a, p) = tupler.unapply(out)
        val offered = subprotocols.encode(p)
        val sttpRequest = request.encode(a)
        if (offered.isEmpty) sttpRequest
        else {
          val previous = sttpRequest.headers.filter(_.is(HeaderNames.SecWebSocketProtocol))
          sttpRequest.header(
            HeaderNames.SecWebSocketProtocol,
            (previous.map(_.value) ++ offered).mkString(", "),
            replaceExisting = true
          )
        }
      }
    }

  /** Decodes values of type `A` from the headers of the opening handshake response.
    *
    * @note Some backends (e.g., the `HttpClient` backends) do not expose these headers.
    */
  trait WebSocketHandshakeResponse[A] {

    /** Decodes the headers of the response of an accepted opening handshake */
    def decode(headers: Headers): Validated[A]

    /** Decodes the response of a rejected opening handshake, if it is a rejection of this
      * endpoint
      */
    def decodeRejection(response: SResponse[String]): Option[R[A]] = None
  }

  lazy val webSocketHandshakeResponse: WebSocketHandshakeResponse[Unit] = _ => Valid(())

  def addWebSocketHandshakeResponseSubprotocol[A, P](
      response: WebSocketHandshakeResponse[A],
      subprotocol: WebSocketSelectedSubprotocol[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeResponse[tupler.Out] =
    new WebSocketHandshakeResponse[tupler.Out] {
      def decode(headers: Headers): Validated[tupler.Out] =
        response
          .decode(headers)
          .zip(
            subprotocol.decode(headers.header(HeaderNames.SecWebSocketProtocol).filter(_.nonEmpty))
          )
    }

  def addWebSocketHandshakeResponseRejection[A, Rej](
      response: WebSocketHandshakeResponse[A],
      rejection: Response[Rej]
  ): WebSocketHandshakeResponse[Either[Rej, A]] =
    new WebSocketHandshakeResponse[Either[Rej, A]] {
      def decode(headers: Headers): Validated[Either[Rej, A]] =
        response.decode(headers).map(Right(_))
      override def decodeRejection(sttpResponse: SResponse[String]): Option[R[Either[Rej, A]]] = {
        val monad = webSocketBackend.responseMonad
        rejection
          .decodeResponse(sttpResponse)
          .map(monad.map(_)(Left(_): Either[Rej, A]))
          .orElse(
            response.decodeRejection(sttpResponse).map(monad.map(_)(Right(_): Either[Rej, A]))
          )
      }
    }

  /** An opened WebSocket connection
    *
    * @param handshake Information carried by the opening handshake response
    * @tparam B Type of information carried by the opening handshake response
    * @tparam C Type of messages sent by the client
    * @tparam S Type of messages sent by the server
    */
  class WebSocketConnection[B, C, S] private[client] (
      val handshake: B,
      ws: SttpWebSocket[R],
      clientMessage: WebSocketMessage[C],
      serverMessage: WebSocketMessage[S]
  ) {
    private implicit def monad: MonadError[R] = ws.monad

    /** Sends a message to the server */
    def send(c: C): R[Unit] = ws.send(clientMessage.encode(c))

    /** Receives the next message sent by the server. Fails with a
      * [[WebSocketMessageDecodingException]] if the message can not be decoded, or with
      * `sttp.ws.WebSocketClosed` if the connection has been closed.
      */
    def receive(): R[S] =
      receiveDataFrame(None).flatMap { frame =>
        serverMessage.decode(frame) match {
          case Valid(s)        => monad.unit(s)
          case Invalid(errors) => monad.error(new WebSocketMessageDecodingException(errors))
        }
      }

    // Concatenates fragmented messages
    private def receiveDataFrame(
        previous: Option[WebSocketFrame.Data[_]]
    ): R[WebSocketFrame.Data[_]] =
      ws.receiveDataFrame().flatMap { frame =>
        val message: WebSocketFrame.Data[_] =
          (previous, frame) match {
            case (Some(WebSocketFrame.Text(start, _, rsv)), WebSocketFrame.Text(end, fin, _)) =>
              WebSocketFrame.Text(start + end, fin, rsv)
            case (Some(WebSocketFrame.Binary(start, _, rsv)), WebSocketFrame.Binary(end, fin, _)) =>
              WebSocketFrame.Binary(start ++ end, fin, rsv)
            case _ => frame
          }
        message match {
          case WebSocketFrame.Text(_, false, _) | WebSocketFrame.Binary(_, false, _) =>
            receiveDataFrame(Some(message))
          case _ => monad.unit(message)
        }
      }

    /** Closes the connection */
    def close(): R[Unit] = ws.close()

    private[client] def withHandshake[B2](handshake: B2): WebSocketConnection[B2, C, S] =
      new WebSocketConnection(handshake, ws, clientMessage, serverMessage)

    /** Whether the connection is open */
    def isOpen(): R[Boolean] = ws.isOpen()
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
      * @param a Information carried by the opening handshake request
      * @param f Function that uses the connection. The connection is closed when the
      *          effect returned by `f` completes.
      * @return The result of `f`, or a failure with a [[WebSocketHandshakeException]] if the
      *         opening handshake failed (including when the selected subprotocol can not be
      *         decoded)
      */
    def apply[T](a: A)(f: WebSocketConnection[B, C, S] => R[T]): R[T] =
      connect(a) { rejected =>
        webSocketBackend.responseMonad.error[T](
          new WebSocketHandshakeException(s"status ${rejected.code}: ${rejected.body}")
        )
      }(f)

    private[client] def connect[T](a: A)(
        onRejection: SResponse[String] => R[T]
    )(f: WebSocketConnection[B, C, S] => R[T]): R[T] = {
      implicit val monad: MonadError[R] = webSocketBackend.responseMonad
      request
        .encode(a)
        .response(asWebSocket[R, T] { ws =>
          response.decode(ws.upgradeHeaders) match {
            case Valid(b) => f(new WebSocketConnection(b, ws, clientMessage, serverMessage))
            case Invalid(errors) =>
              monad.error(new WebSocketHandshakeException(errors.mkString(". ")))
          }
        })
        .send(webSocketBackend)
        .flatMap { response =>
          response.body match {
            case Right(t)    => monad.unit(t)
            case Left(error) => onRejection(response.copy(body = error))
          }
        }
    }
  }

  object WebSocketEndpoint {

    /** Extension methods for WebSocket endpoints whose opening handshake can be rejected
      * (see [[addWebSocketHandshakeResponseRejection]])
      */
    implicit final class RejectableWebSocketEndpointOps[A, Rej, B, C, S](
        endpoint: WebSocketEndpoint[A, Either[Rej, B], C, S]
    ) {

      /** Opens a connection to this WebSocket endpoint, unless the server rejects the opening
        * handshake.
        *
        * @param a Information carried by the opening handshake request
        * @param f Function that uses the connection. The connection is closed when the
        *          effect returned by `f` completes.
        * @return `Left(rejection)` if the server rejected the opening handshake with one of the
        *         rejections of the endpoint, or `Right(t)`, where `t` is the result of `f`.
        *         Fails with a [[WebSocketHandshakeException]] if the opening handshake failed
        *         otherwise, including when the rejection can not be decoded.
        * @note Only the outermost `orRejection` is decoded: endpoints that can be rejected with
        *       several responses should combine them with `orElse` in a single `orRejection`.
        */
      def withRejection[T](a: A)(f: WebSocketConnection[B, C, S] => R[T]): R[Either[Rej, T]] = {
        implicit val monad: MonadError[R] = webSocketBackend.responseMonad
        endpoint.connect[Either[Rej, T]](a) { rejected =>
          endpoint.response.decodeRejection(rejected) match {
            case Some(decoded) =>
              decoded
                .handleError { case NonFatal(error) =>
                  monad.error(
                    new WebSocketHandshakeException(
                      s"the rejection (status ${rejected.code}) can not be decoded: ${error.getMessage}",
                      error
                    )
                  )
                }
                .flatMap {
                  case Left(rejection) => monad.unit(Left(rejection))
                  case Right(_)        =>
                    // The response is a rejection added by an inner `orRejection`, which can
                    // not be returned without a connection
                    monad.error(
                      new WebSocketHandshakeException(
                        s"status ${rejected.code}: rejected by an inner `orRejection`, which `withRejection` can not decode (combine the rejections with `orElse` in a single `orRejection` instead)"
                      )
                    )
                }
            case None =>
              monad.error(
                new WebSocketHandshakeException(s"status ${rejected.code}: ${rejected.body}")
              )
          }
        } { connection =>
          connection.handshake match {
            case Right(b)        => f(connection.withHandshake(b)).map(Right(_))
            case Left(rejection) => monad.unit(Left(rejection))
          }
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
  * [[endpoints4s.sttp.client]] family.
  *
  * @group interpreters
  */
trait WebSocketsWithHandshakeHeaders[R[_]]
    extends algebra.WebSocketsWithHandshakeHeaders
    with WebSockets[R] {

  def addWebSocketHandshakeRequestHeaders[A, H](
      request: WebSocketHandshakeRequest[A],
      headers: RequestHeaders[H]
  )(implicit tupler: Tupler[A, H]): WebSocketHandshakeRequest[tupler.Out] =
    new WebSocketHandshakeRequest[tupler.Out] {
      def encode(out: tupler.Out): SttpRequest = {
        val (a, h) = tupler.unapply(out)
        headers(h, request.encode(a))
      }
    }

  def addWebSocketHandshakeResponseHeaders[A, H](
      response: WebSocketHandshakeResponse[A],
      headers: ResponseHeaders[H]
  )(implicit tupler: Tupler[A, H]): WebSocketHandshakeResponse[tupler.Out] =
    new WebSocketHandshakeResponse[tupler.Out] {
      def decode(httpHeaders: Headers): Validated[tupler.Out] =
        response
          .decode(httpHeaders)
          .zip(headers(httpHeaders.headers.map(h => (h.name.toLowerCase, h.value)).toMap))
    }

}

/** Interpreter for the [[algebra.JsonWebSocketMessages]] algebra in the [[endpoints4s.sttp.client]] family.
  *
  * Requires a JSON entities interpreter (e.g., `JsonEntitiesFromSchemas`) to be mixed in.
  *
  * @group interpreters
  */
trait JsonWebSocketMessages[R[_]] extends algebra.JsonWebSocketMessagesFromCodecs with WebSockets[R]
