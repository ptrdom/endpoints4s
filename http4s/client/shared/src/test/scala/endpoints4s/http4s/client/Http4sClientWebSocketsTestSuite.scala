package endpoints4s.http4s.client

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.implicits._
import endpoints4s.algebra
import endpoints4s.algebra.client.{WebSocketExchange, WebSocketsTestSuite}
import fs2.Stream

import scala.concurrent.Future

/** Implements the client test suite of WebSockets for the http4s client, on the JVM and in web
  * browsers
  */
trait Http4sClientWebSocketsTestSuite[
    T <: algebra.WebSocketsTestApi with WebSockets { type Effect[A] = IO[A] }
] extends WebSocketsTestSuite[T] {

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

  /** Tests the operations of [[WebSocketConnection]] that are not used by [[exchange]] */
  def http4sWebSocketConnectionTestSuite() = {

    "http4s WebSocket connections" should {

      "send streams of messages, and receive messages one by one" in {
        client
          .echoWebSocket(())
          .use { connection =>
            for {
              _ <- Stream("foo", "bar").covary[IO].through(connection.sendPipe).compile.drain
              first <- connection.receive
              second <- connection.receive
            } yield (first, second)
          }
          .unsafeToFuture()
          .map(_ shouldEqual ((Some("foo"), Some("bar"))))
      }
    }
  }
}
