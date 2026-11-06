# WebSockets

## `WebSockets`

This algebra provides vocabulary to describe [WebSocket](https://en.wikipedia.org/wiki/WebSocket)
endpoints.

@coordinates[algebra]

@scaladoc[API documentation](endpoints4s.algebra.WebSockets)

A WebSocket endpoint is described by its opening handshake (a request sent by the client, and
a response sent by the server), the type of messages sent by the client, and the type of
messages sent by the server:

@@snip [WebSocketsDocs.scala](/algebras/algebra/src/test/scala/endpoints4s/algebra/WebSocketsDocs.scala) { #websocket-endpoint }

The type `WebSocketEndpoint[String, Unit, String, String]` represents a WebSocket endpoint
whose opening handshake request carries a `String` (the chat room), whose opening handshake
response carries no information, and whose client and server exchange `String` messages.

The opening handshake request starts from a URL (`webSocketHandshakeRequest(url)`), and the
opening handshake response starts empty (`webSocketHandshakeResponse`). Both can be enriched
with more information (subprotocols, or request headers), the same way `addHeaders` enriches
a regular `Request`.

Messages are either text messages (`textWebSocketMessage`) or binary messages
(`binaryWebSocketMessage`). They can be transformed with `xmap` and `xmapPartial`:

@@snip [WebSocketsDocs.scala](/algebras/algebra/src/test/scala/endpoints4s/algebra/WebSocketsDocs.scala) { #message-xmap }

When a received message can not be decoded, the connection is terminated.

### JSON messages

The `JsonWebSocketMessages` algebra provides `jsonWebSocketMessage[A]`, which describes text
messages containing JSON documents, given an implicit `JsonCodec[A]` (as provided by
@ref[`JsonEntitiesFromSchemas`](json-entities.md) or `JsonEntitiesFromCodecs`):

@@snip [WebSocketsDocs.scala](/algebras/algebra/src/test/scala/endpoints4s/algebra/WebSocketsDocs.scala) { #json-messages }

Interpreters provide a `JsonWebSocketMessages` trait to mix in, along with a JSON entities
interpreter. The OpenAPI interpreter documents the JSON schema of the messages.

### Subprotocols

In the opening handshake, the client can offer a list of
[subprotocols](https://www.rfc-editor.org/rfc/rfc6455#section-1.9) (in the
`Sec-WebSocket-Protocol` request header), and the server can select one of them (in the
`Sec-WebSocket-Protocol` response header). Add the offered subprotocols to the opening
handshake request with `addSubprotocols`, and the selected subprotocol to the opening
handshake response with `addSubprotocol`:

@@snip [WebSocketsDocs.scala](/algebras/algebra/src/test/scala/endpoints4s/algebra/WebSocketsDocs.scala) { #subprotocols }

The client offers subprotocols for each connection, and the server selects one for each
connection. The algebra does not impose any negotiation policy: server implementations
receive the offered subprotocols in the order they were sent (which is, by convention, the
order of preference of the client), and return the selected one.

Since the subprotocols are the only part of the opening handshake request that web browsers
let scripts set (besides the URL), they are sometimes used to carry custom data, such as an
authentication token. `offeredSubprotocols` and `selectedSubprotocol` can be transformed with
`xmap` and `xmapPartial` to model such conventions:

@@snip [WebSocketsDocs.scala](/algebras/algebra/src/test/scala/endpoints4s/algebra/WebSocketsDocs.scala) { #subprotocols-custom-data }

Servers reject the opening handshake with a client error when the offered subprotocols can
not be decoded, and clients fail the connection when the selected subprotocol can not be
decoded.

Keep in mind the following constraints, which are not enforced by the algebra:

- each subprotocol must be an HTTP token, and the offered subprotocols must be distinct
  (web browsers refuse to open a connection otherwise), so custom data has to be encoded
  accordingly (e.g., in base64url),
- the selected subprotocol should be one of the offered subprotocols (clients that comply
  with RFC 6455, including web browsers, fail the connection otherwise),
- some clients (including the Pekko HTTP client) fail the connection when they offered
  subprotocols and the server selected none.

### Rejecting the opening handshake

Servers can reject the opening handshake (e.g., when the client is not authorized) with a
response described by the regular `Response` vocabulary. `orRejection` turns the information
carried by the opening handshake response into an `Either`, whose `Left` side is the
rejection:

@@snip [WebSocketsDocs.scala](/algebras/algebra/src/test/scala/endpoints4s/algebra/WebSocketsDocs.scala) { #rejection }

Server interpreters implement such endpoints with `implementedWithRejection`, which returns
either `Left(rejection)` or `Right((information, handler))`. The OpenAPI interpreter documents
the rejection responses along with the `101` response.

Clients that can read the response of a rejected opening handshake decode the rejection:

| Client | Rejections |
|---|---|
| Pekko HTTP client | decoded from the status code and headers (Pekko HTTP does not expose the body of the response, so it is decoded as empty) |
| sttp client | decoded with `withRejection`, which returns `Left(rejection)` (`apply` fails instead). Backends based on `java.net.http.HttpClient` do not expose the body of the response, so it is decoded as empty |
| http4s client | the connection fails |
| Scala.js web (Fetch) client | `onError` is called (web browsers do not expose the response) |

Since some clients can not read the body of the rejection, prefer carrying the information of
a rejection in its status code and headers, as in the example above.

Apply `orRejection` last: the information added to the opening handshake response afterwards
is not carried by rejections, so clients can not decode them. To reject the opening handshake
with several responses, combine them with `orElse` in a single `orRejection` (the sttp client
only decodes the rejections of the outermost `orRejection`). Clients fail the connection with a
`WebSocketHandshakeException` when a rejection can not be decoded.

## `WebSocketsWithHandshakeHeaders`

@coordinates[algebra]

@scaladoc[API documentation](endpoints4s.algebra.WebSocketsWithHandshakeHeaders)

Web browsers do not let scripts set the headers of the opening handshake (the
[WebSocket API](https://websockets.spec.whatwg.org/) only lets them choose the URL and the
subprotocols). This is why the `WebSockets` algebra only describes the URL and the
subprotocols of the opening handshake. Note that web browsers still send some headers
implicitly, such as cookies.

The `WebSocketsWithHandshakeHeaders` algebra adds the operation `addHeaders` to opening
handshake requests:

@@snip [WebSocketsDocs.scala](/algebras/algebra/src/test/scala/endpoints4s/algebra/WebSocketsDocs.scala) { #websocket-endpoint-with-headers }

It also adds the operation `addHeaders` to opening handshake responses, to describe headers of
the response that accepts the opening handshake. Not all clients can read them: the sttp
client (with backends based on `java.net.http.HttpClient`) and the http4s client fail the
connection when such a header is required.
Browser-based client interpreters do not implement this algebra, so endpoint
definitions that use it can not be interpreted by them: you get a compilation error
instead of a runtime failure. If some of your WebSocket endpoints should be usable from web
browsers, define them in a trait that only extends `WebSockets`.

### Headers sent implicitly by web browsers

Web browsers send some headers implicitly in the opening handshake request, such as `Cookie`
(e.g., to authenticate the user with a session cookie) or `Origin` (which servers should
check to prevent cross-site WebSocket hijacking). Endpoints that are usable from web browsers
can not describe them, since browser clients can not set them, but server implementations can
still read them from the raw opening handshake request.

With the Pekko HTTP server, wrap the route in Pekko HTTP directives:

```scala
extractRequest { request =>
  val origin = request.headers.find(_.is("origin")).map(_.value())
  chat.implementedBy(room => Flow[String].map(message => s"[$room] $message"))
}
```

With the http4s server, use `webSocketRouteWithRequest`:

```scala
webSocketRouteWithRequest { request =>
  val origin = request.headers.get(ci"Origin").map(_.head.value)
  chat.implementedBy(room => _.map(message => s"[$room] $message"))
}
```

## Interpreters

| Interpreter | `WebSockets` | `WebSocketsWithHandshakeHeaders` | Messages are handled by |
|---|---|---|---|
| Pekko HTTP server | ✓ | ✓ | a `Flow[C, S, Any]` |
| http4s server | ✓ | ✓ | a `Pipe[F, C, S]` (routes are built with `webSocketRoutesFromEndpoints`, given a `WebSocketBuilder2`) |
| Pekko HTTP client | ✓ | ✓ | a `Flow[S, C, M]` |
| http4s client | ✓ | ✓ (JVM only) | a `Resource` of `WebSocketConnection` |
| sttp client | ✓ | ✓ | a function of `WebSocketConnection` |
| Scala.js web (Fetch) client | ✓ | | a `WebSocketHandler` |
| OpenAPI | ✓ | ✓ | (documented with an `x-websocket` extension) |

Server interpreters implement endpoints whose opening handshake response carries no
information with `implementedBy`, and the other endpoints with `implementedWithHandshake`,
which also returns the information carried by the opening handshake response.

When a message sent by the client can not be decoded, server interpreters call
`handleWebSocketMessageDecodingError` (which does nothing by default, override it to log the
errors), and complete the stream of messages received by the implementation of the endpoint.
The http4s server then closes the connection with the status code 1007 (invalid data). The
Pekko HTTP server closes it with the status code 1000 (normal closure), because Pekko HTTP
does not let WebSocket handlers choose the status code.

Client interpreters report failures with exceptions defined in their package: a
`WebSocketHandshakeException` when the connection can not be opened (e.g., the server rejected
the opening handshake, or the opening handshake response can not be decoded), and a
`WebSocketMessageDecodingException` when a message sent by the server can not be decoded.

The sttp client backends based on `java.net.http.HttpClient` do not expose the headers of the
opening handshake response, so the selected subprotocol is always decoded from `None` with
these backends.

OpenAPI does not support WebSockets, so the OpenAPI interpreter documents the opening
handshake as a `GET` operation with a `101` response, documents the subprotocols as
`Sec-WebSocket-Protocol` request and response headers, and describes the messages in an
`x-websocket` specification extension.
