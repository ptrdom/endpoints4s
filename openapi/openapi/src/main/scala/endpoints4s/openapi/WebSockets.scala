package endpoints4s
package openapi

import endpoints4s.algebra.Documentation
import endpoints4s.openapi.model.{OpenApi, PathItem, Schema, SecurityRequirement}

/** Interpreter for [[algebra.WebSockets]] that produces OpenAPI documentation.
  *
  * OpenAPI does not support WebSockets. This interpreter documents the opening handshake of
  * WebSocket endpoints as a `GET` operation with a `101` (Switching Protocols) response, and
  * describes the WebSocket messages in an `x-websocket` specification extension:
  *
  * {{{
  *   "x-websocket": {
  *     "clientMessages": { "type": "text", "schema": { "type": "string" } },
  *     "serverMessages": { "type": "binary", "schema": { "type": "string", "format": "binary" } }
  *   }
  * }}}
  *
  * The subprotocols offered by the client are documented as an optional
  * `Sec-WebSocket-Protocol` request header, and the subprotocol selected by the server as an
  * optional `Sec-WebSocket-Protocol` header of the `101` response.
  *
  * WebSocket endpoints can be documented along with the other endpoints:
  *
  * {{{
  *   openApi(Info("API", "1.0"))(someEndpoint, someWebSocketEndpoint)
  * }}}
  *
  * @group interpreters
  */
trait WebSockets extends algebra.WebSockets with EndpointsWithCustomErrors {

  /** @param messageType `"text"` or `"binary"`
    * @param schema      Schema of the message content
    * @param contentType Media type of the message content, if known (e.g., `application/json`)
    */
  case class DocumentedWebSocketMessage(
      messageType: String,
      schema: Schema,
      contentType: Option[String] = None
  )

  type WebSocketMessage[A] = DocumentedWebSocketMessage

  implicit lazy val webSocketMessagePartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketMessage] =
    new PartialInvariantFunctor[WebSocketMessage] {
      def xmapPartial[A, B](
          fa: WebSocketMessage[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketMessage[B] = fa
    }

  lazy val textWebSocketMessage: WebSocketMessage[String] =
    DocumentedWebSocketMessage("text", Schema.simpleString)

  lazy val binaryWebSocketMessage: WebSocketMessage[Array[Byte]] =
    DocumentedWebSocketMessage(
      "binary",
      Schema.Primitive("string", format = Some("binary"), None, None, None)
    )

  /** @param headers The `Sec-WebSocket-Protocol` request header, if subprotocols are offered */
  case class DocumentedOfferedSubprotocols(headers: DocumentedHeaders)

  type WebSocketOfferedSubprotocols[A] = DocumentedOfferedSubprotocols

  implicit lazy val webSocketOfferedSubprotocolsPartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketOfferedSubprotocols] =
    new PartialInvariantFunctor[WebSocketOfferedSubprotocols] {
      def xmapPartial[A, B](
          fa: WebSocketOfferedSubprotocols[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketOfferedSubprotocols[B] = fa
    }

  def offeredSubprotocols(docs: Documentation = None): WebSocketOfferedSubprotocols[Seq[String]] =
    DocumentedOfferedSubprotocols(subprotocolHeader(docs))

  /** @param headers The `Sec-WebSocket-Protocol` response header, if a subprotocol is selected */
  case class DocumentedSelectedSubprotocol(headers: DocumentedHeaders)

  type WebSocketSelectedSubprotocol[A] = DocumentedSelectedSubprotocol

  implicit lazy val webSocketSelectedSubprotocolPartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketSelectedSubprotocol] =
    new PartialInvariantFunctor[WebSocketSelectedSubprotocol] {
      def xmapPartial[A, B](
          fa: WebSocketSelectedSubprotocol[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketSelectedSubprotocol[B] = fa
    }

  def selectedSubprotocol(
      docs: Documentation = None
  ): WebSocketSelectedSubprotocol[Option[String]] =
    DocumentedSelectedSubprotocol(subprotocolHeader(docs))

  private def subprotocolHeader(docs: Documentation): DocumentedHeaders =
    DocumentedHeaders(
      List(
        DocumentedHeader("Sec-WebSocket-Protocol", docs, required = false, Schema.simpleString)
      )
    )

  type WebSocketEndpoint[A, B, C, S] = DocumentedEndpoint

  /** A [[DocumentedEndpoint]] whose operation contains the `x-websocket` extension */
  class DocumentedWebSocketEndpoint(
      handshakeRequest: DocumentedRequest,
      handshakeResponses: List[DocumentedResponse],
      handshakeSecurityRequirements: Seq[SecurityRequirement],
      endpointDocs: EndpointDocs,
      val clientMessage: DocumentedWebSocketMessage,
      val serverMessage: DocumentedWebSocketMessage
  ) extends DocumentedEndpoint(
        handshakeRequest,
        handshakeResponses,
        handshakeSecurityRequirements,
        endpointDocs
      ) {

    // Keep the messages when the endpoint is transformed (e.g., by `withSecurityRequirements`
    // or `mapEndpointDocs`)
    override def copy(
        request: DocumentedRequest,
        response: List[DocumentedResponse],
        securityRequirements: Seq[SecurityRequirement],
        docs: EndpointDocs
    ): DocumentedEndpoint =
      new DocumentedWebSocketEndpoint(
        request,
        response,
        securityRequirements,
        docs,
        clientMessage,
        serverMessage
      )

    override def additionalSchemas: Seq[Schema] =
      List(clientMessage.schema, serverMessage.schema)

    override lazy val item: PathItem = {
      // Document the endpoint as a regular endpoint, and then add the extension
      val operations =
        DocumentedEndpoint(request, response, securityRequirements, docs).item.operations
      PathItem(operations.map { case (method, operation) =>
        method -> operation.withExtensions(
          operation.extensions + ("x-websocket" -> webSocketExtension)
        )
      })
    }

    private def webSocketExtension: _root_.ujson.Value = {
      def messageJson(message: DocumentedWebSocketMessage): _root_.ujson.Value =
        _root_.ujson.Obj.from(
          List("type" -> _root_.ujson.Str(message.messageType)) ++
            message.contentType.map("contentType" -> _root_.ujson.Str(_)) ++
            List("schema" -> OpenApi.schemaJson(message.schema))
        )
      _root_.ujson.Obj(
        "clientMessages" -> messageJson(clientMessage),
        "serverMessages" -> messageJson(serverMessage)
      )
    }
  }

  /** @param request The `GET` request of the opening handshake */
  case class DocumentedWebSocketHandshakeRequest(request: DocumentedRequest)

  type WebSocketHandshakeRequest[A] = DocumentedWebSocketHandshakeRequest

  def webSocketHandshakeRequest[A](url: Url[A]): WebSocketHandshakeRequest[A] =
    DocumentedWebSocketHandshakeRequest(
      DocumentedRequest(Get, url, emptyRequestHeaders, None, emptyRequest)
    )

  def addWebSocketHandshakeRequestSubprotocols[A, P](
      request: WebSocketHandshakeRequest[A],
      subprotocols: WebSocketOfferedSubprotocols[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeRequest[tupler.Out] =
    addHandshakeRequestHeaders(request, subprotocols.headers)

  private[openapi] def addHandshakeRequestHeaders(
      request: DocumentedWebSocketHandshakeRequest,
      headers: DocumentedHeaders
  ): DocumentedWebSocketHandshakeRequest =
    DocumentedWebSocketHandshakeRequest(
      request.request.copy(headers =
        DocumentedHeaders(request.request.headers.value ++ headers.value)
      )
    )

  /** @param headers    The headers of the `101` response, which accepts the opening handshake
    * @param rejections The responses that reject the opening handshake
    */
  case class DocumentedWebSocketHandshakeResponse(
      headers: DocumentedHeaders,
      rejections: List[DocumentedResponse] = Nil
  )

  type WebSocketHandshakeResponse[A] = DocumentedWebSocketHandshakeResponse

  lazy val webSocketHandshakeResponse: WebSocketHandshakeResponse[Unit] =
    DocumentedWebSocketHandshakeResponse(DocumentedHeaders(Nil))

  def addWebSocketHandshakeResponseSubprotocol[A, P](
      response: WebSocketHandshakeResponse[A],
      subprotocol: WebSocketSelectedSubprotocol[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeResponse[tupler.Out] =
    response.copy(headers = DocumentedHeaders(response.headers.value ++ subprotocol.headers.value))

  def addWebSocketHandshakeResponseRejection[A, R](
      response: WebSocketHandshakeResponse[A],
      rejection: Response[R]
  ): WebSocketHandshakeResponse[Either[R, A]] =
    response.copy(rejections = response.rejections ++ rejection)

  def webSocketEndpoint[A, B, C, S](
      request: WebSocketHandshakeRequest[A],
      response: WebSocketHandshakeResponse[B],
      clientMessage: WebSocketMessage[C],
      serverMessage: WebSocketMessage[S],
      docs: EndpointDocs = EndpointDocs()
  ): WebSocketEndpoint[A, B, C, S] =
    new DocumentedWebSocketEndpoint(
      request.request,
      DocumentedResponse(101, "Switching Protocols", response.headers, Map.empty) ::
        response.rejections,
      Nil,
      docs,
      clientMessage,
      serverMessage
    )

}

/** Interpreter for [[algebra.WebSocketsWithHandshakeHeaders]] that produces OpenAPI
  * documentation (see [[WebSockets]]).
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
    addHandshakeRequestHeaders(request, headers)

  def addWebSocketHandshakeResponseHeaders[A, H](
      response: WebSocketHandshakeResponse[A],
      headers: ResponseHeaders[H]
  )(implicit tupler: Tupler[A, H]): WebSocketHandshakeResponse[tupler.Out] =
    response.copy(headers = DocumentedHeaders(response.headers.value ++ headers.value))

}

/** Interpreter for [[algebra.JsonWebSocketMessages]] that documents the JSON schema of the
  * messages (see [[WebSockets]]).
  *
  * @group interpreters
  */
trait JsonWebSocketMessages
    extends algebra.JsonWebSocketMessages
    with WebSockets
    with JsonEntitiesFromSchemas {

  def jsonWebSocketMessage[A](implicit codec: JsonSchema[A]): WebSocketMessage[A] =
    DocumentedWebSocketMessage("text", toSchema(codec.docs), Some("application/json"))

}
