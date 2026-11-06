package endpoints4s.algebra

import endpoints4s.{PartialInvariantFunctor, Tupler}

/** Algebra interface for describing WebSocket endpoints.
  *
  * A WebSocket endpoint is described by its opening handshake (a request sent by the client,
  * and a response sent by the server), by the type of messages sent by the client to the
  * server, and by the type of messages sent by the server to the client.
  *
  * This algebra only uses the parts of the opening handshake that every client can control,
  * including web browsers: the URL (path and query string) and the subprotocols. Browsers do
  * not let scripts set other handshake request headers (they still send some headers
  * implicitly, such as cookies), so endpoints that need handshake request headers have to be
  * described with the [[WebSocketsWithHandshakeHeaders]] algebra, which is not implemented by
  * browser-based client interpreters.
  *
  * Example:
  *
  * {{{
  *   val chat: WebSocketEndpoint[String, Unit, String, String] =
  *     webSocketEndpoint(
  *       webSocketHandshakeRequest(path / "chat" / segment[String]("room")),
  *       webSocketHandshakeResponse,
  *       clientMessage = textWebSocketMessage,
  *       serverMessage = textWebSocketMessage
  *     )
  * }}}
  *
  * @group algebras
  */
trait WebSockets extends EndpointsWithCustomErrors {

  /** Describes how values of type `A` are carried by WebSocket messages.
    *
    * Messages are either text messages or binary messages.
    *
    * @note This type has implicit methods provided by the [[PartialInvariantFunctorSyntax]]
    *       and [[InvariantFunctorSyntax]] classes.
    * @group types
    */
  type WebSocketMessage[A]

  /** Provides the operations `xmap` and `xmapPartial`. When a received message fails to be
    * decoded, the connection is terminated (see each interpreter for the details).
    *
    * @see [[PartialInvariantFunctorSyntax]] and [[InvariantFunctorSyntax]]
    * @group operations
    */
  implicit def webSocketMessagePartialInvariantFunctor: PartialInvariantFunctor[WebSocketMessage]

  /** Text messages
    *
    * @group operations
    */
  def textWebSocketMessage: WebSocketMessage[String]

  /** Binary messages
    *
    * @group operations
    */
  def binaryWebSocketMessage: WebSocketMessage[Array[Byte]]

  /** Describes how values of type `A` are carried by the subprotocols offered by the client
    * in the opening handshake request (the `Sec-WebSocket-Protocol` header).
    *
    * The subprotocols are the only part of the opening handshake request, besides the URL,
    * that web browsers let scripts set. Besides negotiating an actual subprotocol, they are
    * sometimes used to carry custom data (e.g., an authentication token).
    *
    * Each subprotocol must be an HTTP token (see RFC 7230), and the subprotocols offered by a
    * client must be distinct. Web browsers refuse to open a connection otherwise, so custom
    * data has to be encoded accordingly (e.g., in base64url).
    *
    * @note This type has implicit methods provided by the [[PartialInvariantFunctorSyntax]]
    *       and [[InvariantFunctorSyntax]] classes.
    * @group types
    */
  type WebSocketOfferedSubprotocols[A]

  /** Provides the operations `xmap` and `xmapPartial`. When the subprotocols offered by the
    * client fail to be decoded, servers reject the opening handshake with a client error.
    *
    * @see [[PartialInvariantFunctorSyntax]] and [[InvariantFunctorSyntax]]
    * @group operations
    */
  implicit def webSocketOfferedSubprotocolsPartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketOfferedSubprotocols]

  /** The subprotocols offered by the client, in the order they appear in the opening
    * handshake request (which is, by convention, the order of preference of the client).
    * The list is empty if the client offered no subprotocols.
    *
    * @param docs Documentation (used by documentation interpreters)
    * @group operations
    */
  def offeredSubprotocols(docs: Documentation = None): WebSocketOfferedSubprotocols[Seq[String]]

  /** Describes how values of type `A` are carried by the subprotocol selected by the server
    * in the opening handshake response (the `Sec-WebSocket-Protocol` header).
    *
    * The selected subprotocol should be one of the subprotocols offered by the client:
    * clients complying with RFC 6455 (including web browsers) fail the connection otherwise.
    * Some clients (e.g., the Pekko HTTP client) also fail the connection when they offered
    * subprotocols and the server did not select any.
    *
    * @note This type has implicit methods provided by the [[PartialInvariantFunctorSyntax]]
    *       and [[InvariantFunctorSyntax]] classes.
    * @group types
    */
  type WebSocketSelectedSubprotocol[A]

  /** Provides the operations `xmap` and `xmapPartial`. When the subprotocol selected by the
    * server fails to be decoded, clients fail the connection.
    *
    * @see [[PartialInvariantFunctorSyntax]] and [[InvariantFunctorSyntax]]
    * @group operations
    */
  implicit def webSocketSelectedSubprotocolPartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketSelectedSubprotocol]

  /** The subprotocol selected by the server, if any.
    *
    * @param docs Documentation (used by documentation interpreters)
    * @group operations
    */
  def selectedSubprotocol(docs: Documentation = None): WebSocketSelectedSubprotocol[Option[String]]

  /** Information carried by the opening handshake request of a WebSocket endpoint.
    *
    * @group types
    */
  type WebSocketHandshakeRequest[A]

  /** An opening handshake request carrying the given URL.
    *
    * Use the operations of [[WebSocketHandshakeRequestSyntax]] to add subprotocols:
    *
    * {{{
    *   webSocketHandshakeRequest(path / "chat").addSubprotocols(offeredSubprotocols())
    * }}}
    *
    * @group operations
    */
  def webSocketHandshakeRequest[A](url: Url[A]): WebSocketHandshakeRequest[A]

  /** Add the subprotocols offered by the client to the opening handshake `request`.
    *
    * @group operations
    */
  def addWebSocketHandshakeRequestSubprotocols[A, P](
      request: WebSocketHandshakeRequest[A],
      subprotocols: WebSocketOfferedSubprotocols[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeRequest[tupler.Out]

  /** Extension methods for [[WebSocketHandshakeRequest]].
    *
    * @group operations
    */
  implicit final class WebSocketHandshakeRequestSyntax[A](request: WebSocketHandshakeRequest[A]) {

    /** Add the subprotocols offered by the client */
    def addSubprotocols[P](subprotocols: WebSocketOfferedSubprotocols[P])(implicit
        tupler: Tupler[A, P]
    ): WebSocketHandshakeRequest[tupler.Out] =
      addWebSocketHandshakeRequestSubprotocols(request, subprotocols)
  }

  /** Information carried by the opening handshake response of a WebSocket endpoint.
    *
    * @group types
    */
  type WebSocketHandshakeResponse[A]

  /** An opening handshake response carrying no information.
    *
    * Use the operations of [[WebSocketHandshakeResponseSyntax]] to add a selected
    * subprotocol:
    *
    * {{{
    *   webSocketHandshakeResponse.addSubprotocol(selectedSubprotocol())
    * }}}
    *
    * @group operations
    */
  def webSocketHandshakeResponse: WebSocketHandshakeResponse[Unit]

  /** Add the subprotocol selected by the server to the opening handshake `response`.
    *
    * @group operations
    */
  def addWebSocketHandshakeResponseSubprotocol[A, P](
      response: WebSocketHandshakeResponse[A],
      subprotocol: WebSocketSelectedSubprotocol[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeResponse[tupler.Out]

  /** Extension methods for [[WebSocketHandshakeResponse]].
    *
    * @group operations
    */
  implicit final class WebSocketHandshakeResponseSyntax[A](
      response: WebSocketHandshakeResponse[A]
  ) {

    /** Add the subprotocol selected by the server */
    def addSubprotocol[P](subprotocol: WebSocketSelectedSubprotocol[P])(implicit
        tupler: Tupler[A, P]
    ): WebSocketHandshakeResponse[tupler.Out] =
      addWebSocketHandshakeResponseSubprotocol(response, subprotocol)

    /** Let the server reject the opening handshake with the given `rejection` response
      * (see [[addWebSocketHandshakeResponseRejection]])
      */
    def orRejection[R](rejection: Response[R]): WebSocketHandshakeResponse[Either[R, A]] =
      addWebSocketHandshakeResponseRejection(response, rejection)
  }

  /** Let the server reject the opening handshake with the given `rejection` response,
    * instead of accepting it with the given `response`.
    *
    * The information carried by the opening handshake response becomes `Either[R, A]`: the
    * server rejects the opening handshake with `Left(r)`, and accepts it with `Right(a)`.
    *
    * {{{
    *   webSocketHandshakeResponse.orRejection(
    *     response(Forbidden, emptyResponse, headers = responseHeader("X-Rejection-Reason"))
    *   )
    * }}}
    *
    * Clients that can read the response of a rejected opening handshake decode `Left(r)`.
    * Other clients, including web browsers (which do not expose that response), fail the
    * connection instead. Some clients can only read the status code and the headers of that
    * response (see each interpreter for the details), so prefer carrying the information of
    * the rejection in them rather than in the body.
    *
    * To let the server reject the opening handshake with several responses, combine them with
    * `orElse` and apply this operation once, rather than applying it several times (some
    * clients only decode the rejections of the outermost application):
    *
    * {{{
    *   webSocketHandshakeResponse.orRejection(
    *     response(Unauthorized, emptyResponse).orElse(response(Forbidden, emptyResponse))
    *   )
    * }}}
    *
    * @note Apply this operation last: the information added to the opening handshake response
    *       afterwards (e.g., a selected subprotocol) is not carried by rejections, so clients
    *       can not decode them.
    * @group operations
    */
  def addWebSocketHandshakeResponseRejection[A, R](
      response: WebSocketHandshakeResponse[A],
      rejection: Response[R]
  ): WebSocketHandshakeResponse[Either[R, A]]

  /** Information carried by a WebSocket endpoint.
    *
    * @tparam A Information carried by the opening handshake request
    * @tparam B Information carried by the opening handshake response
    * @tparam C Information carried by each message sent by the client to the server
    * @tparam S Information carried by each message sent by the server to the client
    * @group types
    */
  type WebSocketEndpoint[A, B, C, S]

  /** Define a WebSocket endpoint.
    *
    * Example:
    *
    * {{{
    *   val chat: WebSocketEndpoint[(String, Seq[String]), Option[String], String, String] =
    *     webSocketEndpoint(
    *       webSocketHandshakeRequest(path / "chat" / segment[String]("room"))
    *         .addSubprotocols(offeredSubprotocols()),
    *       webSocketHandshakeResponse.addSubprotocol(selectedSubprotocol()),
    *       clientMessage = textWebSocketMessage,
    *       serverMessage = textWebSocketMessage
    *     )
    * }}}
    *
    * @param request       Opening handshake request
    * @param response      Opening handshake response
    * @param clientMessage Messages sent by the client to the server
    * @param serverMessage Messages sent by the server to the client
    * @param docs          Documentation (used by documentation interpreters)
    * @group operations
    */
  def webSocketEndpoint[A, B, C, S](
      request: WebSocketHandshakeRequest[A],
      response: WebSocketHandshakeResponse[B],
      clientMessage: WebSocketMessage[C],
      serverMessage: WebSocketMessage[S],
      docs: EndpointDocs = EndpointDocs()
  ): WebSocketEndpoint[A, B, C, S]

}

/** Enriches the [[WebSockets]] algebra with opening handshakes that carry headers.
  *
  * Web browsers do not let scripts set handshake request headers, nor read handshake response
  * headers, so this algebra is only implemented by interpreters that can (servers, and
  * non-browser clients).
  * Endpoint definitions that should also be usable from web browsers must extend
  * [[WebSockets]] only.
  *
  * Example:
  *
  * {{{
  *   val notifications: WebSocketEndpoint[(String, String), Unit, String, String] =
  *     webSocketEndpoint(
  *       webSocketHandshakeRequest(path / "notifications" / segment[String]("topic"))
  *         .addHeaders(requestHeader("Authorization")),
  *       webSocketHandshakeResponse,
  *       clientMessage = textWebSocketMessage,
  *       serverMessage = textWebSocketMessage
  *     )
  * }}}
  *
  * @group algebras
  */
trait WebSocketsWithHandshakeHeaders extends WebSockets {

  /** Add the given `headers` to the opening handshake `request`.
    *
    * @group operations
    */
  def addWebSocketHandshakeRequestHeaders[A, H](
      request: WebSocketHandshakeRequest[A],
      headers: RequestHeaders[H]
  )(implicit tupler: Tupler[A, H]): WebSocketHandshakeRequest[tupler.Out]

  /** Extension methods for [[WebSocketHandshakeRequest]].
    *
    * @group operations
    */
  implicit final class WebSocketHandshakeRequestHeadersSyntax[A](
      request: WebSocketHandshakeRequest[A]
  ) {

    /** Add request headers */
    def addHeaders[H](headers: RequestHeaders[H])(implicit
        tupler: Tupler[A, H]
    ): WebSocketHandshakeRequest[tupler.Out] =
      addWebSocketHandshakeRequestHeaders(request, headers)
  }

  /** Add the given `headers` to the opening handshake `response` (the response that accepts
    * the opening handshake).
    *
    * Some clients can not read these headers (see each interpreter for the details).
    *
    * @group operations
    */
  def addWebSocketHandshakeResponseHeaders[A, H](
      response: WebSocketHandshakeResponse[A],
      headers: ResponseHeaders[H]
  )(implicit tupler: Tupler[A, H]): WebSocketHandshakeResponse[tupler.Out]

  /** Extension methods for [[WebSocketHandshakeResponse]].
    *
    * @group operations
    */
  implicit final class WebSocketHandshakeResponseHeadersSyntax[A](
      response: WebSocketHandshakeResponse[A]
  ) {

    /** Add response headers */
    def addHeaders[H](headers: ResponseHeaders[H])(implicit
        tupler: Tupler[A, H]
    ): WebSocketHandshakeResponse[tupler.Out] =
      addWebSocketHandshakeResponseHeaders(response, headers)
  }

}
