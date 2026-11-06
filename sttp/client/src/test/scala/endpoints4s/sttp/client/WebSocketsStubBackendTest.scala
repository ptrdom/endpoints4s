package endpoints4s.sttp.client

import _root_.sttp.capabilities.{WebSockets => SttpWebSockets}
import _root_.sttp.client3.{Request, Response, SttpBackend}
import _root_.sttp.client3.testing.SttpBackendStub
import _root_.sttp.model.{Header, HeaderNames, Headers, StatusCode}
import _root_.sttp.monad.{FutureMonad, MonadError}
import _root_.sttp.ws.{WebSocket, WebSocketFrame}
import _root_.sttp.ws.testing.WebSocketStub
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AsyncWordSpec

import java.util.concurrent.ConcurrentLinkedQueue

import scala.concurrent.Future

/** The client test suite runs with the `HttpClient` backend, which does not expose the headers
  * of the opening handshake response, nor the body of the response of a rejected opening
  * handshake. These tests check how they are decoded, with a stub backend that exposes them.
  */
class WebSocketsStubBackendTest extends AsyncWordSpec with Matchers {

  /** A client whose backend answers every opening handshake with `respond`, and adds the
    * requests to `requests`
    */
  def client(
      respond: => Response[Any],
      requests: ConcurrentLinkedQueue[Request[_, _]] = new ConcurrentLinkedQueue()
  ): WebSocketsTestClient = {
    val backend: SttpBackend[Future, SttpWebSockets] =
      SttpBackendStub.asynchronousFuture
        .whenRequestMatches { request => requests.add(request); true }
        .thenRespond(respond)
    new WebSocketsTestClient("http://localhost", backend)
  }

  /** Accepts the opening handshake with the given `upgradeHeaders`. The connection replies to
    * each text message with the same message.
    */
  def accept(upgradeHeaders: Header*): Response[Any] = {
    val webSocket = WebSocketStub.noInitialReceive
      .thenRespond {
        case text: WebSocketFrame.Text => List(text)
        case _                         => Nil
      }
      .build[Future](new FutureMonad())
    Response(withUpgradeHeaders(webSocket, upgradeHeaders), StatusCode.SwitchingProtocols)
  }

  def withUpgradeHeaders(webSocket: WebSocket[Future], headers: Seq[Header]): WebSocket[Future] =
    new WebSocket[Future] {
      def receive(): Future[WebSocketFrame] = webSocket.receive()
      def send(f: WebSocketFrame, isContinuation: Boolean): Future[Unit] =
        webSocket.send(f, isContinuation)
      def isOpen(): Future[Boolean] = webSocket.isOpen()
      def upgradeHeaders: Headers = Headers(headers.toList)
      implicit def monad: MonadError[Future] = webSocket.monad
    }

  "WebSocket endpoints" should {

    "decode the selected subprotocol" in {
      val requests = new ConcurrentLinkedQueue[Request[_, _]]()
      val c = client(accept(Header(HeaderNames.SecWebSocketProtocol, "a")), requests)
      c.subprotocolWebSocket(Seq("b", "a")) { connection =>
        for {
          open <- connection.isOpen()
          _ <- connection.send("foo")
          reply <- connection.receive()
        } yield (open, connection.handshake, reply)
      }.map { case (open, selected, reply) =>
        open shouldBe true
        selected shouldEqual Some("a")
        reply shouldEqual "foo"
        requests.peek().header(HeaderNames.SecWebSocketProtocol) shouldEqual Some("b, a")
      }
    }

    "decode custom subprotocols" in {
      val c = client(accept(Header(HeaderNames.SecWebSocketProtocol, "endpoints4s")))
      c.tokenWebSocket("secret")(connection => Future.successful(connection.handshake)).map {
        _ shouldEqual (())
      }
    }

    "fail when the selected subprotocol can not be decoded" in {
      val c = client(accept(Header(HeaderNames.SecWebSocketProtocol, "other")))
      recoverToSucceededIf[WebSocketHandshakeException] {
        c.tokenWebSocket("secret")(connection => Future.successful(connection.handshake))
      }
    }

    "decode the headers of the opening handshake response" in {
      val c = client(accept(Header("X-Session", "session-1")))
      c.responseHeadersWebSocket(())(connection => Future.successful(connection.handshake)).map {
        _ shouldEqual "session-1"
      }
    }

    "send the subprotocols along with the headers of the opening handshake" in {
      val requests = new ConcurrentLinkedQueue[Request[_, _]]()
      val c = client(accept(Header(HeaderNames.SecWebSocketProtocol, "b")), requests)
      c.headersAndSubprotocolsWebSocket(("<", ">", Seq("b", "a"))) { connection =>
        Future.successful(connection.handshake)
      }.map { selected =>
        selected shouldEqual Some("b")
        requests.peek().header("X-Suffix") shouldEqual Some(">")
        requests.peek().header(HeaderNames.SecWebSocketProtocol) shouldEqual Some("b, a")
      }
    }

    "decode the body of the rejection of the opening handshake" in {
      val c = client(Response("Invalid token", StatusCode.Forbidden))
      c.guardedWithBodyWebSocket.withRejection("wrong")(_ => Future.unit).map {
        _ shouldEqual Left("Invalid token")
      }
    }
  }
}
