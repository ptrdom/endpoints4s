package endpoints4s.algebra

import endpoints4s.algebra

/** WebSocket endpoints exchanging JSON messages, used by the client and server test suites.
  *
  * `jsonWebSocket` replies to each `User` with the same user, one year older.
  */
trait JsonWebSocketsTestApi extends WebSocketsTestApi with algebra.JsonWebSocketMessages {

  implicit def webSocketUserCodec: JsonCodec[User]

  val jsonWebSocket: WebSocketEndpoint[Unit, Unit, User, User] =
    webSocketEndpoint(
      webSocketHandshakeRequest(path / "ws" / "json"),
      webSocketHandshakeResponse,
      jsonWebSocketMessage[User],
      jsonWebSocketMessage[User]
    )

}

/** [[JsonWebSocketsTestApi]] for interpreters of [[JsonEntitiesFromSchemas]] */
trait JsonWebSocketsFromSchemasTestApi
    extends JsonWebSocketsTestApi
    with algebra.JsonEntitiesFromSchemas {

  implicit lazy val webSocketUserCodec: JsonSchema[User] =
    (field[String]("name") zip field[Int]("age"))
      .xmap((User.apply _).tupled)(user => (user.name, user.age))
      .named("WebSocketUser")

}
