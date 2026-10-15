package endpoints4s.pekkohttp.server

import endpoints4s.{Invalid, algebra}

import java.util.concurrent.ConcurrentLinkedQueue

/* implements the endpoint using a codecs-based json handling */
class EndpointsCodecsTestApi
    extends EndpointsTestApi
    with algebra.JsonFromCodecTestApi
    with algebra.circe.JsonFromCirceCodecTestApi
    with algebra.ChunkedEntitiesTestApi
    with algebra.ChunkedJsonEntitiesTestApi
    with algebra.circe.CounterCodecCirce
    with algebra.BasicAuthenticationTestApi
    with algebra.SumTypedEntitiesTestApi
    with algebra.WebSocketsWithHandshakeHeadersTestApi
    with JsonEntitiesFromCodecs
    with ChunkedJsonEntities
    with BasicAuthentication
    with WebSocketsWithHandshakeHeaders {

  val webSocketMessageDecodingErrors = new ConcurrentLinkedQueue[String]()

  override def handleWebSocketMessageDecodingError(invalid: Invalid): Unit =
    invalid.errors.foreach(webSocketMessageDecodingErrors.add)
}
