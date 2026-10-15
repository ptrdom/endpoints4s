package endpoints4s.http4s.client

import endpoints4s.{Tupler, Validated, algebra}
import org.http4s.{Headers, Method}
import org.http4s.client.websocket.WSRequest

/** Interpreter for the [[algebra.WebSocketsWithHandshakeHeaders]] algebra in the
  * [[endpoints4s.http4s.client]] family.
  *
  * Only available on the JVM: the `WSClientHighLevel` implementation for web browsers
  * (http4s-dom) can not send handshake headers.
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
    new WebSocketHandshakeRequest[tupler.Out] {
      def encode(out: tupler.Out): WSRequest = {
        val (a, h) = tupler.unapply(out)
        val wsRequest = request.encode(a)
        // Reuse the interpretation of `RequestHeaders`, which operates on http4s requests
        val withHeaders =
          headers(
            h,
            org.http4s.Request[Effect](Method.GET, wsRequest.uri, headers = wsRequest.headers)
          )
        wsRequest.withHeaders(withHeaders.headers)
      }
    }

  /** The http4s WebSocket client does not expose the headers of the opening handshake
    * response, so they are decoded from an empty list of headers: required headers make the
    * connection fail, and optional headers are always decoded as `None`.
    */
  def addWebSocketHandshakeResponseHeaders[A, H](
      response: WebSocketHandshakeResponse[A],
      headers: ResponseHeaders[H]
  )(implicit tupler: Tupler[A, H]): WebSocketHandshakeResponse[tupler.Out] =
    new WebSocketHandshakeResponse[tupler.Out] {
      def decode(selected: Option[String]): Validated[tupler.Out] =
        response.decode(selected).zip(headers(Headers.empty))
    }

}
