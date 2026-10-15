package endpoints4s.fetch.future

import endpoints4s.algebra
import endpoints4s.algebra.client.{WebSocketExchange, WebSocketsTestSuite}
import endpoints4s.fetch.{EndpointsSettings, WebSocketConnection, WebSocketHandler, WebSockets}

import scala.collection.mutable.ListBuffer
import scala.concurrent.{ExecutionContextExecutor, Future, Promise}
import scala.scalajs.concurrent.JSExecutionContext

class WebSocketsTestClient(val settings: EndpointsSettings)
    extends Endpoints
    with WebSockets
    with algebra.WebSocketsTestApi

class FetchClientWebSocketsTest extends WebSocketsTestSuite[WebSocketsTestClient] {

  implicit override def executionContext: ExecutionContextExecutor = JSExecutionContext.queue

  val client: WebSocketsTestClient = new WebSocketsTestClient(
    EndpointsSettings().withBaseUri(Some(s"http://localhost:$stubServerPortHTTP"))
  )

  def call[Req, Resp](endpoint: client.Endpoint[Req, Resp], args: Req): Future[Resp] =
    endpoint(args).future

  def exchange[A, B, C, S](
      endpoint: client.WebSocketEndpoint[A, B, C, S],
      a: A,
      messages: Seq[C],
      expectedReplies: Int
  ): Future[WebSocketExchange[B, S]] = {
    val result = Promise[WebSocketExchange[B, S]]()
    val replies = ListBuffer.empty[S]
    var handshake: Option[B] = None
    endpoint(
      a,
      new WebSocketHandler[B, C, S] {
        override def onOpen(connection: WebSocketConnection[C], b: B): Unit = {
          handshake = Some(b)
          messages.foreach(connection.send)
        }
        def onMessage(connection: WebSocketConnection[C], message: S): Unit = {
          replies += message
          if (replies.size == expectedReplies) {
            handshake.foreach(b => result.trySuccess(WebSocketExchange(b, replies.toList)))
            connection.close()
          }
        }
        override def onClose(code: Int, reason: String, wasClean: Boolean): Unit = {
          result.tryFailure(new Exception(s"Connection closed after ${replies.size} replies"))
          ()
        }
        override def onError(error: Throwable): Unit = {
          result.tryFailure(error)
          ()
        }
      }
    )
    result.future
  }
  webSocketsTestSuite()
}
