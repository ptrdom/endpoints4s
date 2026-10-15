package endpoints4s.algebra

import endpoints4s.{Invalid, Valid, algebra}

import scala.util.Try

/** WebSocket endpoints used by the client and server test suites.
  *
  * The expected behavior of each endpoint is the following:
  *
  *  - `echoWebSocket` replies to each message with the same message,
  *  - `binaryEchoWebSocket` replies to each message with the same message,
  *  - `greetingWebSocket` replies to each message `m` with `s"$m, $name!"`,
  *  - `incrementWebSocket` replies to each message `n` with `n + 1`,
  *  - `subprotocolWebSocket` selects the last subprotocol offered by the client, and replies
  *    to each message with the offered subprotocols separated by commas,
  *  - `tokenWebSocket` replies to each message `m` with `s"$token:$m"`,
  *  - `guardedWebSocket` rejects the opening handshake with a `Forbidden` response with the
  *    header `X-Rejection-Reason: Invalid token` unless the token is `secret`, and replies to
  *    each message with the same message.
  */
trait WebSocketsTestApi extends algebra.Endpoints with algebra.WebSockets {

  lazy val intWebSocketMessage: WebSocketMessage[Int] =
    textWebSocketMessage.xmapPartial(s =>
      Try(s.toInt).toOption match {
        case Some(n) => Valid(n)
        case None    => Invalid(s"Invalid integer: $s")
      }
    )(_.toString)

  val echoWebSocket: WebSocketEndpoint[Unit, Unit, String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "ws" / "echo"),
      webSocketHandshakeResponse,
      textWebSocketMessage,
      textWebSocketMessage
    )

  val binaryEchoWebSocket: WebSocketEndpoint[Unit, Unit, Array[Byte], Array[Byte]] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "ws" / "binary-echo"),
      webSocketHandshakeResponse,
      binaryWebSocketMessage,
      binaryWebSocketMessage
    )

  val greetingWebSocket: WebSocketEndpoint[String, Unit, String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "ws" / "greeting" /? qs[String]("name")),
      webSocketHandshakeResponse,
      textWebSocketMessage,
      textWebSocketMessage
    )

  val incrementWebSocket: WebSocketEndpoint[Unit, Unit, Int, Int] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "ws" / "increment"),
      webSocketHandshakeResponse,
      intWebSocketMessage,
      intWebSocketMessage
    )

  val subprotocolWebSocket: WebSocketEndpoint[Seq[String], Option[String], String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "ws" / "subprotocol")
        .addSubprotocols(offeredSubprotocols()),
      webSocketHandshakeResponse.addSubprotocol(selectedSubprotocol()),
      textWebSocketMessage,
      textWebSocketMessage
    )

  /** Carries a token in the subprotocols offered by the client: the client offers the
    * subprotocols `endpoints4s` and `token.<token>`, and the server selects `endpoints4s`.
    */
  val tokenWebSocket: WebSocketEndpoint[String, Unit, String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "ws" / "token").addSubprotocols(
        offeredSubprotocols().xmapPartial {
          case Seq("endpoints4s", token) if token.startsWith("token.") =>
            Valid(token.stripPrefix("token."))
          case offered => Invalid(s"Invalid subprotocols: ${offered.mkString(", ")}")
        }(token => Seq("endpoints4s", s"token.$token"))
      ),
      webSocketHandshakeResponse.addSubprotocol(
        selectedSubprotocol().xmapPartial {
          case Some("endpoints4s") => Valid(())
          case selected            => Invalid(s"Invalid selected subprotocol: $selected")
        }(_ => Some("endpoints4s"))
      ),
      textWebSocketMessage,
      textWebSocketMessage
    )

  val guardedWebSocket: WebSocketEndpoint[String, Either[String, Unit], String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "ws" / "guarded" /? qs[String]("token")),
      webSocketHandshakeResponse.orRejection(
        response(Forbidden, emptyResponse, headers = responseHeader("X-Rejection-Reason"))
      ),
      textWebSocketMessage,
      textWebSocketMessage
    )
}

/** WebSocket endpoints whose opening handshake carries headers.
  *
  *  - `headersWebSocket` replies to each message `m` with `s"$prefix$m$suffix"`, where
  *    `prefix` is taken from the URL and `suffix` from the `X-Suffix` handshake header,
  *  - `responseHeadersWebSocket` sends the header `X-Session: session-1` in the opening
  *    handshake response, and replies to each message with the same message,
  *  - `headersAndSubprotocolsWebSocket` selects the first subprotocol offered by the client,
  *    and replies to each message `m` with `s"$prefix$m$suffix:${offered.mkString(",")}"`.
  */
trait WebSocketsWithHandshakeHeadersTestApi
    extends WebSocketsTestApi
    with algebra.WebSocketsWithHandshakeHeaders {

  val headersWebSocket: WebSocketEndpoint[(String, String), Unit, String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "ws" / "headers" / segment[String]("prefix"))
        .addHeaders(requestHeader("X-Suffix")),
      webSocketHandshakeResponse,
      textWebSocketMessage,
      textWebSocketMessage
    )

  val headersAndSubprotocolsWebSocket
      : WebSocketEndpoint[(String, String, Seq[String]), Option[String], String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(
        path / "ws" / "headers-and-subprotocols" / segment[String]("prefix")
      )
        .addHeaders(requestHeader("X-Suffix"))
        .addSubprotocols(offeredSubprotocols()),
      webSocketHandshakeResponse.addSubprotocol(selectedSubprotocol()),
      textWebSocketMessage,
      textWebSocketMessage
    )

  val responseHeadersWebSocket: WebSocketEndpoint[Unit, String, String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "ws" / "response-headers"),
      webSocketHandshakeResponse.addHeaders(responseHeader("X-Session")),
      textWebSocketMessage,
      textWebSocketMessage
    )
}
