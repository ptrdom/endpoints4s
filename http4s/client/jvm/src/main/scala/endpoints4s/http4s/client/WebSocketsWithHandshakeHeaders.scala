package endpoints4s.http4s.client

import endpoints4s.{Tupler, algebra}
import org.http4s.Method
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

}
