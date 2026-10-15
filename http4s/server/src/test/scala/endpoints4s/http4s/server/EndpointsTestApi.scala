package endpoints4s.http4s.server

import cats.effect.{IO, Sync}
import endpoints4s.{Invalid, algebra}

import java.util.concurrent.ConcurrentLinkedQueue

class EndpointsTestApi
    extends Endpoints[IO]
    with BasicAuthentication
    with JsonEntitiesFromSchemas
    with Assets
    with WebSocketsWithHandshakeHeaders
    with JsonWebSocketMessages
    with algebra.WebSocketsWithHandshakeHeadersTestApi
    with algebra.JsonWebSocketsFromSchemasTestApi
    with algebra.AssetsTestApi
    with algebra.EndpointsTestApi
    with algebra.BasicAuthenticationTestApi
    with algebra.JsonEntitiesFromSchemasTestApi
    with algebra.TextEntitiesTestApi
    with algebra.SumTypedEntitiesTestApi {

  implicit def userCodec: JsonSchema[algebra.User] = userJsonSchema

  def EffectSync: Sync[Effect] = Sync[IO]

  type AssetContent = fs2.Stream[Effect, Byte]

  def noopAssetContent: fs2.Stream[Effect, Byte] = fs2.Stream.empty

  def notFoundAssetResponse: AssetResponse = AssetResponse.NotFound

  val webSocketMessageDecodingErrors = new ConcurrentLinkedQueue[String]()

  override def handleWebSocketMessageDecodingError(invalid: Invalid): IO[Unit] =
    IO(invalid.errors.foreach(webSocketMessageDecodingErrors.add))
}
