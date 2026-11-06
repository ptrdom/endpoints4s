package endpoints4s.fetch

import endpoints4s.algebra.Documentation
import endpoints4s.{Invalid, PartialInvariantFunctor, Tupler, Valid, Validated, algebra}
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.typedarray._

/** Handles the events of a WebSocket connection
  *
  * @tparam B Type of information carried by the opening handshake response
  * @tparam C Type of messages sent by the client
  * @tparam S Type of messages sent by the server
  */
trait WebSocketHandler[B, C, S] {

  /** Called when the connection has been opened, with the information carried by the
    * opening handshake response
    */
  def onOpen(connection: WebSocketConnection[C], handshake: B): Unit = ()

  /** Called when a message has been received from the server */
  def onMessage(connection: WebSocketConnection[C], message: S): Unit

  /** Called when the connection has been closed */
  def onClose(code: Int, reason: String, wasClean: Boolean): Unit = ()

  /** Called when the connection failed:
    *
    *  - with a [[WebSocketHandshakeException]] if the connection could not be opened (e.g.,
    *    because the server rejected the opening handshake, in which case web browsers do not
    *    provide any detail), or if the selected subprotocol could not be decoded,
    *  - with a [[WebSocketMessageDecodingException]] if a message sent by the server could
    *    not be decoded,
    *  - with another exception if the connection failed after it was opened.
    *
    * The connection is then closed.
    */
  def onError(error: Throwable): Unit = ()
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

/** An opened (or opening) WebSocket connection
  *
  * @tparam C Type of messages sent by the client
  */
trait WebSocketConnection[C] {

  /** Sends a message to the server (the connection must be open) */
  def send(c: C): Unit

  /** Closes the connection. Web browsers only accept the code 1000, or a code between 3000
    * and 4999.
    */
  def close(code: Int = 1000, reason: String = ""): Unit

  /** The underlying `WebSocket` */
  def webSocket: dom.WebSocket
}

/** Opening handshake request
  *
  * @param url          URL (path and query string) of the request, relative to the base URI
  * @param subprotocols Subprotocols offered by the client
  */
final case class WebSocketHandshakeRequestParts(url: String, subprotocols: Seq[String])

/** Interpreter for the [[algebra.WebSockets]] algebra based on the browser `WebSocket` API.
  *
  * Web browsers do not let scripts set the headers of the opening handshake, so this
  * interpreter does not implement [[algebra.WebSocketsWithHandshakeHeaders]].
  *
  * {{{
  *   chat("general", new WebSocketHandler[Unit, String, String] {
  *     override def onOpen(connection: WebSocketConnection[String], handshake: Unit): Unit =
  *       connection.send("Hello")
  *     def onMessage(connection: WebSocketConnection[String], message: String): Unit =
  *       println(message)
  *   })
  * }}}
  *
  * @group interpreters
  */
trait WebSockets extends algebra.WebSockets with EndpointsWithCustomErrors {

  /** Decodes values of type `A` from the data of `message` events (a `String` for text
    * messages, or an `ArrayBuffer` for binary messages), and encodes them into the data
    * sent by the `WebSocket`.
    */
  trait WebSocketMessage[A] {
    def decode(data: Any): Validated[A]
    def send(a: A, webSocket: dom.WebSocket): Unit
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
          def decode(data: Any): Validated[B] = fa.decode(data).flatMap(f)
          def send(b: B, webSocket: dom.WebSocket): Unit = fa.send(g(b), webSocket)
        }
    }

  lazy val textWebSocketMessage: WebSocketMessage[String] =
    new WebSocketMessage[String] {
      def decode(data: Any): Validated[String] =
        data match {
          case text: String => Valid(text)
          case _            => Invalid("Expected a text message")
        }
      def send(text: String, webSocket: dom.WebSocket): Unit = webSocket.send(text)
    }

  lazy val binaryWebSocketMessage: WebSocketMessage[Array[Byte]] =
    new WebSocketMessage[Array[Byte]] {
      def decode(data: Any): Validated[Array[Byte]] =
        data match {
          case buffer: ArrayBuffer => Valid(new Int8Array(buffer).toArray)
          case _                   => Invalid("Expected a binary message")
        }
      def send(bytes: Array[Byte], webSocket: dom.WebSocket): Unit =
        webSocket.send(bytes.toTypedArray.buffer)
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
    a => WebSocketHandshakeRequestParts(url.encode(a), Nil)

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

  /** Decodes values of type `A` from the subprotocol selected by the server (web browsers do
    * not expose the other headers of the opening handshake response).
    */
  trait WebSocketHandshakeResponse[A] {
    def decode(subprotocol: Option[String]): Validated[A]
  }

  lazy val webSocketHandshakeResponse: WebSocketHandshakeResponse[Unit] = _ => Valid(())

  def addWebSocketHandshakeResponseSubprotocol[A, P](
      response: WebSocketHandshakeResponse[A],
      subprotocol: WebSocketSelectedSubprotocol[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeResponse[tupler.Out] =
    new WebSocketHandshakeResponse[tupler.Out] {
      def decode(selected: Option[String]): Validated[tupler.Out] =
        response.decode(selected).zip(subprotocol.decode(selected))
    }

  /** Rejections of the opening handshake can not be decoded: web browsers do not expose the
    * response of a rejected opening handshake, so the connection fails instead.
    */
  def addWebSocketHandshakeResponseRejection[A, R](
      response: WebSocketHandshakeResponse[A],
      rejection: Response[R]
  ): WebSocketHandshakeResponse[Either[R, A]] =
    selected => response.decode(selected).map(Right(_))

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
      * Web browsers throw a `SyntaxError` if the offered subprotocols are not distinct HTTP
      * tokens. Relative URLs are resolved against the location of the current page, so outside
      * of web browsers (e.g., in Node.js) the base URI of the settings must be absolute.
      *
      * @param a       Information carried by the opening handshake request
      * @param handler Handles the events of the connection
      * @return The connection (which is not open yet)
      */
    def apply(a: A, handler: WebSocketHandler[B, C, S]): WebSocketConnection[C] = {
      val parts = request.encode(a)
      val ws =
        if (parts.subprotocols.isEmpty) new dom.WebSocket(webSocketUrl(parts.url))
        else new dom.WebSocket(webSocketUrl(parts.url), js.Array(parts.subprotocols: _*))
      ws.binaryType = "arraybuffer"
      val connection =
        new WebSocketConnection[C] {
          def send(c: C): Unit = clientMessage.send(c, ws)
          def close(code: Int, reason: String): Unit = ws.close(code, reason)
          def webSocket: dom.WebSocket = ws
        }
      var opened = false
      ws.onopen = _ => {
        opened = true
        response.decode(Option(ws.protocol).filter(_.nonEmpty)) match {
          case Valid(b) => handler.onOpen(connection, b)
          case Invalid(errors) =>
            handler.onError(new WebSocketHandshakeException(errors.mkString(". ")))
            ws.close()
        }
      }
      ws.onmessage = event =>
        serverMessage.decode(event.data) match {
          case Valid(s) => handler.onMessage(connection, s)
          case Invalid(errors) =>
            handler.onError(new WebSocketMessageDecodingException(errors))
            ws.close()
        }
      ws.onerror = _ =>
        handler.onError(
          if (opened) new Exception("WebSocket connection failed")
          else
            new WebSocketHandshakeException(
              "the connection could not be opened (web browsers do not provide details)"
            )
        )
      ws.onclose = event => handler.onClose(event.code, event.reason, event.wasClean)
      connection
    }

    private def webSocketUrl(url: String): String = {
      // There is no `location` outside of web browsers (e.g., in Node.js)
      val location =
        if (js.typeOf(js.Dynamic.global.location) == "undefined") None
        else Some(js.Dynamic.global.location.href.asInstanceOf[String])
      WebSockets.webSocketUrl(settings.baseUri.getOrElse("") + url, location)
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

object WebSockets {

  /** Resolves the URL of a WebSocket endpoint, and uses the `ws` or `wss` scheme (older
    * browsers do not accept `http` or `https`).
    *
    * @param url      URL of the endpoint, which must be absolute if there is no `location`
    * @param location URL of the current page, against which relative URLs are resolved
    */
  private[fetch] def webSocketUrl(url: String, location: Option[String]): String = {
    val absoluteUrl = location match {
      case Some(base) => new dom.URL(url, base)
      case None       => new dom.URL(url)
    }
    absoluteUrl.protocol match {
      case "http:"  => absoluteUrl.protocol = "ws:"
      case "https:" => absoluteUrl.protocol = "wss:"
      case _        => ()
    }
    absoluteUrl.href
  }
}

/** Interpreter for the [[algebra.JsonWebSocketMessages]] algebra in the [[endpoints4s.fetch]] family.
  *
  * Requires a JSON entities interpreter (e.g., `JsonEntitiesFromSchemas`) to be mixed in.
  *
  * @group interpreters
  */
trait JsonWebSocketMessages extends algebra.JsonWebSocketMessagesFromCodecs with WebSockets
