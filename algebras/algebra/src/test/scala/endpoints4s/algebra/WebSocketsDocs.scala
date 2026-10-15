package endpoints4s.algebra

import endpoints4s.{Invalid, Valid}

//#websocket-endpoint
trait ChatEndpoints extends Endpoints with WebSockets {

  // Client and server exchange text messages
  val chat: WebSocketEndpoint[String, Unit, String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "chat" / segment[String]("room")),
      webSocketHandshakeResponse,
      clientMessage = textWebSocketMessage,
      serverMessage = textWebSocketMessage
    )

}
//#websocket-endpoint

//#websocket-endpoint-with-headers
trait NotificationEndpoints extends Endpoints with WebSocketsWithHandshakeHeaders {

  // The opening handshake carries an `Authorization` header,
  // so web browsers can not connect to this endpoint
  val notifications: WebSocketEndpoint[(String, String), Unit, String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "notifications" / segment[String]("topic"))
        .addHeaders(requestHeader("Authorization")),
      webSocketHandshakeResponse,
      clientMessage = textWebSocketMessage,
      serverMessage = textWebSocketMessage
    )

}
//#websocket-endpoint-with-headers

trait WebSocketsDocs extends Endpoints with WebSockets {

  //#subprotocols
  // The client offers a list of subprotocols, and the server selects one of them (or none)
  val versionedChat: WebSocketEndpoint[Seq[String], Option[String], String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "chat").addSubprotocols(offeredSubprotocols()),
      webSocketHandshakeResponse.addSubprotocol(selectedSubprotocol()),
      textWebSocketMessage,
      textWebSocketMessage
    )
  //#subprotocols

  //#subprotocols-custom-data
  // Web browsers can not set handshake headers, but they can set the offered subprotocols:
  // the client offers the subprotocols `chat` and `token.<token>`, and the server selects `chat`
  val authenticatedChat: WebSocketEndpoint[String, Unit, String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "authenticated-chat").addSubprotocols(
        offeredSubprotocols().xmapPartial {
          case Seq("chat", token) if token.startsWith("token.") =>
            Valid(token.stripPrefix("token."))
          case _ => Invalid("Missing token")
        }(token => Seq("chat", s"token.$token"))
      ),
      webSocketHandshakeResponse.addSubprotocol(
        selectedSubprotocol().xmapPartial {
          case Some("chat") => Valid(())
          case _            => Invalid("Unexpected subprotocol")
        }(_ => Some("chat"))
      ),
      textWebSocketMessage,
      textWebSocketMessage
    )
  //#subprotocols-custom-data

  //#rejection
  // The server rejects the opening handshake with a `Forbidden` response, unless the token
  // passed in the query string is valid. The reason of the rejection is carried by a header
  // rather than by the body, so that all the clients that decode rejections can read it
  val guardedChat: WebSocketEndpoint[String, Either[String, Unit], String, String] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "guarded-chat" /? qs[String]("token")),
      webSocketHandshakeResponse.orRejection(
        response(Forbidden, emptyResponse, headers = responseHeader("X-Rejection-Reason"))
      ),
      textWebSocketMessage,
      textWebSocketMessage
    )
  //#rejection
  //#message-xmap
  val numbers: WebSocketMessage[Int] =
    textWebSocketMessage.xmapPartial(s =>
      endpoints4s.Validated.fromOption(scala.util.Try(s.toInt).toOption)(s"Invalid integer: $s")
    )(_.toString)
  //#message-xmap

}

//#json-messages
case class ChatMessage(author: String, text: String)

trait JsonChatEndpoints extends Endpoints with JsonEntitiesFromSchemas with JsonWebSocketMessages {

  implicit val chatMessageSchema: JsonSchema[ChatMessage] =
    (field[String]("author") zip field[String]("text"))
      .xmap((ChatMessage.apply _).tupled)(message => (message.author, message.text))

  // Client and server exchange JSON documents in text messages
  val jsonChat: WebSocketEndpoint[Unit, Unit, ChatMessage, ChatMessage] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "chat"),
      webSocketHandshakeResponse,
      jsonWebSocketMessage[ChatMessage],
      jsonWebSocketMessage[ChatMessage]
    )

}
//#json-messages
