package endpoints4s.algebra

/** Enriches the [[WebSockets]] algebra with WebSocket messages containing JSON documents.
  *
  * Like [[JsonEntities]], this algebra is generally used along with
  * [[JsonEntitiesFromSchemas]] or [[JsonEntitiesFromCodecs]], which define the `JsonCodec`
  * type:
  *
  * {{{
  *   trait ChatEndpoints extends Endpoints with JsonEntitiesFromSchemas with JsonWebSocketMessages {
  *
  *     implicit val messageSchema: JsonSchema[ChatMessage] = ...
  *
  *     val chat: WebSocketEndpoint[Unit, Unit, ChatMessage, ChatMessage] =
  *       webSocketEndpoint(
  *         webSocketHandshakeRequest(path / "chat"),
  *         webSocketHandshakeResponse,
  *         jsonWebSocketMessage[ChatMessage],
  *         jsonWebSocketMessage[ChatMessage]
  *       )
  *   }
  * }}}
  *
  * @group algebras
  */
trait JsonWebSocketMessages extends WebSockets with JsonCodecs {

  /** Text messages containing a JSON document, given an implicit `JsonCodec[A]`.
    *
    * When a received message is not a text message, or does not contain a valid JSON
    * document, it fails to be decoded (see [[WebSockets]]).
    *
    * @group operations
    */
  def jsonWebSocketMessage[A: JsonCodec]: WebSocketMessage[A]

}

/** Implements [[JsonWebSocketMessages]] in terms of [[JsonEntitiesFromCodecs]], by
  * encoding JSON documents into text messages.
  *
  * This trait is used by interpreters, and is not useful to end-users.
  *
  * @group algebras
  */
trait JsonWebSocketMessagesFromCodecs extends JsonWebSocketMessages with JsonEntitiesFromCodecs {

  def jsonWebSocketMessage[A: JsonCodec]: WebSocketMessage[A] = {
    val codec = stringCodec[A]
    textWebSocketMessage.xmapPartial(text => codec.decode(text))(a => codec.encode(a))
  }

}
