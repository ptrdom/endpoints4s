package endpoints4s.http4s.client

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import endpoints4s.algebra
import endpoints4s.algebra.client.JsonWebSocketsTestSuite
import org.http4s.Uri
import org.http4s.client.websocket.WSClientHighLevel
import org.http4s.dom.{FetchClientBuilder, WebSocketClient}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.concurrent.JSExecutionContext

class TestWebSocketsClient(authority: Uri.Authority, scheme: Uri.Scheme)
    extends Endpoints[IO](authority, scheme, FetchClientBuilder[IO].create)
    with WebSockets
    with JsonEntitiesFromSchemas
    with JsonWebSocketMessages
    with algebra.WebSocketsTestApi
    with algebra.JsonWebSocketsFromSchemasTestApi {
  val webSocketClient: WSClientHighLevel[IO] = WebSocketClient[IO]
}

class Http4sClientWebSocketsTest
    extends JsonWebSocketsTestSuite[TestWebSocketsClient]
    with Http4sClientWebSocketsTestSuite[TestWebSocketsClient] {

  implicit override def executionContext: ExecutionContext = JSExecutionContext.queue

  val client = new TestWebSocketsClient(
    Uri.Authority(host = Uri.RegName("localhost"), port = Some(stubServerPortHTTP)),
    Uri.Scheme.http
  )

  def call[Req, Resp](endpoint: client.Endpoint[Req, Resp], args: Req): Future[Resp] =
    endpoint.sendAndConsume(args).unsafeToFuture()

  webSocketsTestSuite()
  jsonWebSocketsTestSuite()
  http4sWebSocketConnectionTestSuite()
}
