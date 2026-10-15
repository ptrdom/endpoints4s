package endpoints4s.http4s.client

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.implicits._
import endpoints4s.algebra
import endpoints4s.algebra.client.{JsonWebSocketsTestSuite, WebSocketExchange, WebSocketsTestSuite}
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
    extends WebSocketsTestSuite[TestWebSocketsClient]
    with JsonWebSocketsTestSuite[TestWebSocketsClient] {

  implicit override def executionContext: ExecutionContext = JSExecutionContext.queue

  val client = new TestWebSocketsClient(
    Uri.Authority(host = Uri.RegName("localhost"), port = Some(stubServerPortHTTP)),
    Uri.Scheme.http
  )

  def call[Req, Resp](endpoint: client.Endpoint[Req, Resp], args: Req): Future[Resp] =
    endpoint.sendAndConsume(args).unsafeToFuture()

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
}
