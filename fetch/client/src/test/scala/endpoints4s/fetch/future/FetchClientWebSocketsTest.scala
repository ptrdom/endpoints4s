package endpoints4s.fetch.future

import endpoints4s.algebra
import endpoints4s.algebra.client.{JsonWebSocketsTestSuite, WebSocketExchange, WebSocketsTestSuite}
import endpoints4s.fetch.{
  EndpointsSettings,
  JsonEntitiesFromSchemas,
  JsonWebSocketMessages,
  WebSocketConnection,
  WebSocketHandler,
  WebSocketHandshakeException,
  WebSocketMessageDecodingException,
  WebSockets
}

import scala.collection.mutable.ListBuffer
import scala.concurrent.{ExecutionContextExecutor, Future, Promise}
import scala.scalajs.concurrent.JSExecutionContext

class WebSocketsTestClient(val settings: EndpointsSettings)
    extends Endpoints
    with WebSockets
    with JsonEntitiesFromSchemas
    with JsonWebSocketMessages
    with algebra.WebSocketsTestApi
    with algebra.JsonWebSocketsFromSchemasTestApi

class FetchClientWebSocketsTest
    extends WebSocketsTestSuite[WebSocketsTestClient]
    with JsonWebSocketsTestSuite[WebSocketsTestClient] {

  implicit override def executionContext: ExecutionContextExecutor = JSExecutionContext.queue

  val client: WebSocketsTestClient = new WebSocketsTestClient(
    EndpointsSettings().withBaseUri(Some(s"http://localhost:$stubServerPortHTTP"))
  )

  def call[Req, Resp](endpoint: client.Endpoint[Req, Resp], args: Req): Future[Resp] =
    endpoint(args).future

  def isHandshakeFailure(error: Throwable): Boolean =
    error.isInstanceOf[WebSocketHandshakeException]

  def isMessageDecodingFailure(error: Throwable): Boolean =
    error.isInstanceOf[WebSocketMessageDecodingException]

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
  jsonWebSocketsTestSuite()

  // Operations that are specific to this interpreter
  "Fetch WebSocket connections" should {

    "be closed with a status code and a reason" in {
      val closed = Promise[(Int, String)]()
      client.echoWebSocket(
        (),
        new WebSocketHandler[Unit, String, String] {
          override def onOpen(connection: WebSocketConnection[String], handshake: Unit): Unit =
            connection.close(3000, "done")
          def onMessage(connection: WebSocketConnection[String], message: String): Unit = ()
          override def onClose(code: Int, reason: String, wasClean: Boolean): Unit = {
            closed.trySuccess((code, reason))
            ()
          }
          override def onError(error: Throwable): Unit = {
            closed.tryFailure(error)
            ()
          }
        }
      )
      closed.future.map(_ shouldEqual ((3000, "done")))
    }

    "resolve URLs against the location of the page, if any" in {
      WebSockets.webSocketUrl("http://example.com/ws/echo", None) shouldEqual
        "ws://example.com/ws/echo"
      WebSockets.webSocketUrl("/ws/echo?name=a", Some("https://example.com/app/")) shouldEqual
        "wss://example.com/ws/echo?name=a"
      WebSockets.webSocketUrl("ws/echo", Some("http://example.com/app/")) shouldEqual
        "ws://example.com/app/ws/echo"
    }
  }
}
