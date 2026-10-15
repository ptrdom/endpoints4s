package endpoints4s.http4s.client

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.implicits._
import endpoints4s.algebra
import endpoints4s.algebra.client.{
  JsonWebSocketsTestSuite,
  WebSocketExchange,
  WebSocketsWithHandshakeHeadersTestSuite
}
import org.http4s.Uri
import org.http4s.client.Client
import org.http4s.client.websocket.WSClientHighLevel
import org.http4s.jdkhttpclient.{JdkHttpClient, JdkWSClient}

import scala.concurrent.Future

class TestWebSocketsClient(
    authority: Uri.Authority,
    scheme: Uri.Scheme,
    client: Client[IO],
    val webSocketClient: WSClientHighLevel[IO]
) extends Endpoints[IO](authority, scheme, client)
    with WebSocketsWithHandshakeHeaders
    with JsonEntitiesFromSchemas
    with JsonWebSocketMessages
    with algebra.WebSocketsWithHandshakeHeadersTestApi
    with algebra.JsonWebSocketsFromSchemasTestApi

class Http4sClientWebSocketsTest
    extends WebSocketsWithHandshakeHeadersTestSuite[TestWebSocketsClient]
    with JsonWebSocketsTestSuite[TestWebSocketsClient] {

  val ((httpClient, webSocketClient), shutdown) =
    (JdkHttpClient.simple[IO], JdkWSClient.simple[IO]).tupled.allocated.unsafeRunSync()

  val client = new TestWebSocketsClient(
    Uri.Authority(host = Uri.RegName("localhost"), port = Some(stubServerPortHTTP)),
    Uri.Scheme.http,
    httpClient,
    webSocketClient
  )

  def call[Req, Resp](endpoint: client.Endpoint[Req, Resp], args: Req): Future[Resp] =
    endpoint.sendAndConsume(args).unsafeToFuture()

  // The http4s WebSocket client does not expose the headers of the opening handshake response
  override def exposesHandshakeResponseHeaders: Boolean = false

  def isHandshakeFailure(error: Throwable): Boolean =
    error.isInstanceOf[WebSocketHandshakeException]

  def isMessageDecodingFailure(error: Throwable): Boolean =
    error.isInstanceOf[WebSocketMessageDecodingException]

  def exchange[A, B, C, S](
      endpoint: client.WebSocketEndpoint[A, B, C, S],
      a: A,
      messages: Seq[C],
      expectedReplies: Int
  ): Future[WebSocketExchange[B, S]] =
    endpoint(a)
      .use { connection =>
        for {
          _ <- messages.toList.traverse_(connection.send)
          replies <- connection.receiveStream.take(expectedReplies.toLong).compile.toList
          _ <- IO.raiseWhen(replies.size != expectedReplies)(
            new Exception(s"Connection closed after ${replies.size} replies")
          )
        } yield WebSocketExchange(connection.handshake, replies)
      }
      .unsafeToFuture()

  webSocketsTestSuite()
  jsonWebSocketsTestSuite()
  webSocketsWithHandshakeHeadersTestSuite()

  override def afterAll(): Unit = {
    shutdown.unsafeRunSync()
    super.afterAll()
  }
}
