package endpoints4s.algebra.client

import endpoints4s.Invalid
import org.scalatest.Assertion
import endpoints4s.algebra.{
  JsonWebSocketsTestApi,
  User,
  WebSocketsTestApi,
  WebSocketsWithHandshakeHeadersTestApi
}

import scala.concurrent.Future

/** Outcome of a WebSocket exchange
  *
  * @param handshake Information carried by the opening handshake response
  * @param replies   Messages received from the server
  */
case class WebSocketExchange[B, S](handshake: B, replies: Seq[S])

/** Client test suite for the [[endpoints4s.algebra.WebSockets]] algebra.
  *
  * The tests are run against the stub server, which implements the endpoints of
  * [[WebSocketsTestApi]], and which replies `"zero"` (not a valid integer) to the
  * message `0` sent to the `incrementWebSocket` endpoint.
  */
trait WebSocketsTestSuite[T <: WebSocketsTestApi] extends ClientTestBase[T] {

  /** Opens a connection to the WebSocket `endpoint`, sends the `messages` to the server,
    * waits for `expectedReplies` messages from the server, and closes the connection.
    *
    * The returned `Future` fails if the opening handshake fails (including when the
    * selected subprotocol can not be decoded), if a message sent by the server can not be
    * decoded, or if the connection is closed before `expectedReplies` messages were received.
    */
  def exchange[A, B, C, S](
      endpoint: client.WebSocketEndpoint[A, B, C, S],
      a: A,
      messages: Seq[C],
      expectedReplies: Int
  ): Future[WebSocketExchange[B, S]]

  /** Whether the client can tell which subprotocol was selected by the server */
  def exposesSelectedSubprotocol: Boolean = true

  /** Whether the client can read the headers of the opening handshake response */
  def exposesHandshakeResponseHeaders: Boolean = true

  /** Whether the client decodes the rejections of the opening handshake (otherwise, it fails
    * the connection)
    */
  def decodesHandshakeRejections: Boolean = false

  /** Opens a connection to the WebSocket `endpoint`, and returns the rejection of the opening
    * handshake, if any
    */
  def handshakeRejection[A, R, B, C, S](
      endpoint: client.WebSocketEndpoint[A, Either[R, B], C, S],
      a: A
  ): Future[Option[R]] =
    exchange(endpoint, a, Nil, 0).map(_.handshake.left.toOption)

  /** Whether `error` is the error reported by the client when the opening handshake fails */
  def isHandshakeFailure(error: Throwable): Boolean

  /** Whether `error` is the error reported by the client when a message sent by the server can
    * not be decoded
    */
  def isMessageDecodingFailure(error: Throwable): Boolean

  /** Checks that `future` fails with an error that satisfies `expected` */
  def failsWith(future: => Future[Any])(expected: Throwable => Boolean): Future[Assertion] =
    recoverToExceptionIf[Throwable](future).map { error =>
      assert(expected(error), s"Unexpected error: $error")
    }

  def webSocketsTestSuite() = {

    "WebSockets" should {

      "exchange text messages" in {
        exchange(client.echoWebSocket, (), Seq("foo", "bar"), 2).map { result =>
          result.replies shouldEqual Seq("foo", "bar")
        }
      }

      "exchange binary messages" in {
        exchange(client.binaryEchoWebSocket, (), Seq(Array[Byte](1, 2), Array[Byte](3)), 2)
          .map { result =>
            result.replies.map(_.toList) shouldEqual Seq(List[Byte](1, 2), List[Byte](3))
          }
      }

      "encode the URL of the opening handshake" in {
        exchange(client.greetingWebSocket, "Jérôme & Alice", Seq("Hello"), 1).map { result =>
          result.replies shouldEqual Seq("Hello, Jérôme & Alice!")
        }
      }

      "encode and decode messages" in {
        exchange(client.incrementWebSocket, (), Seq(1, 41), 2).map { result =>
          result.replies shouldEqual Seq(2, 42)
        }
      }

      "fail when a message sent by the server can not be decoded" in {
        failsWith(exchange(client.incrementWebSocket, (), Seq(0), 1))(isMessageDecodingFailure)
      }

      "offer subprotocols in the given order, and decode the selected subprotocol" in {
        // The stub server selects the last offered subprotocol, and replies with all of them
        exchange(client.subprotocolWebSocket, Seq("b", "a"), Seq("foo"), 1).map { result =>
          result.replies shouldEqual Seq("b,a")
          if (exposesSelectedSubprotocol) {
            result.handshake shouldEqual Some("a")
          } else succeed
        }
      }

      "not offer subprotocols when there are none" in {
        exchange(client.subprotocolWebSocket, Nil, Seq("foo"), 1).map { result =>
          result.replies shouldEqual Seq("")
          result.handshake shouldEqual None
        }
      }

      if (exposesSelectedSubprotocol) {
        "encode and decode custom subprotocols" in {
          exchange(client.tokenWebSocket, "secret", Seq("foo"), 1).map { result =>
            result.replies shouldEqual Seq("secret:foo")
          }
        }
      }

      "fail when the selected subprotocol can not be decoded" in {
        val invalidSelection = {
          import client._
          webSocketEndpoint(
            webSocketHandshakeRequest(path / "ws" / "subprotocol")
              .addSubprotocols(offeredSubprotocols()),
            webSocketHandshakeResponse.addSubprotocol(
              selectedSubprotocol().xmapPartial(selected =>
                Invalid(s"Unexpected selected subprotocol: $selected"): endpoints4s.Validated[Unit]
              )(_ => None)
            ),
            textWebSocketMessage,
            textWebSocketMessage
          )
        }
        failsWith(exchange(invalidSelection, Seq("foo"), Seq("foo"), 1))(isHandshakeFailure)
      }

      "accept the opening handshake when the server does" in {
        exchange(client.guardedWebSocket, "secret", Seq("foo"), 1).map { result =>
          result.replies shouldEqual Seq("foo")
          result.handshake shouldEqual Right(())
        }
      }

      if (decodesHandshakeRejections) {
        "decode the rejection of the opening handshake" in {
          handshakeRejection(client.guardedWebSocket, "wrong").map { rejection =>
            rejection shouldEqual Some("Invalid token")
          }
        }
      } else {
        "fail when the server rejects the opening handshake" in {
          failsWith(exchange(client.guardedWebSocket, "wrong", Seq("foo"), 1))(isHandshakeFailure)
        }
      }

      "fail when the opening handshake fails" in {
        val missing = {
          import client._
          webSocketEndpoint(
            webSocketHandshakeRequest(path / "ws" / "missing"),
            webSocketHandshakeResponse,
            textWebSocketMessage,
            textWebSocketMessage
          )
        }
        failsWith(exchange(missing, (), Seq("foo"), 1))(isHandshakeFailure)
      }
    }
  }
}

/** Client test suite for the [[endpoints4s.algebra.WebSocketsWithHandshakeHeaders]] algebra. */
trait WebSocketsWithHandshakeHeadersTestSuite[T <: WebSocketsWithHandshakeHeadersTestApi]
    extends WebSocketsTestSuite[T] {

  def webSocketsWithHandshakeHeadersTestSuite() = {

    "WebSockets with handshake headers" should {

      "send the headers of the opening handshake" in {
        exchange(client.headersWebSocket, ("<", ">"), Seq("foo", "bar"), 2).map { result =>
          result.replies shouldEqual Seq("<foo>", "<bar>")
        }
      }

      if (exposesHandshakeResponseHeaders) {
        "decode the headers of the opening handshake response" in {
          exchange(client.responseHeadersWebSocket, (), Seq("foo"), 1).map { result =>
            result.handshake shouldEqual "session-1"
            result.replies shouldEqual Seq("foo")
          }
        }
      } else {
        "fail when the headers of the opening handshake response can not be read" in {
          failsWith(exchange(client.responseHeadersWebSocket, (), Seq("foo"), 1))(
            isHandshakeFailure
          )
        }
      }

      "send the headers and the subprotocols of the opening handshake" in {
        exchange(client.headersAndSubprotocolsWebSocket, ("<", ">", Seq("b", "a")), Seq("foo"), 1)
          .map { result =>
            result.replies shouldEqual Seq("<foo>:b,a")
            if (exposesSelectedSubprotocol) {
              result.handshake shouldEqual Some("b")
            } else succeed
          }
      }
    }
  }
}

/** Client test suite for the [[endpoints4s.algebra.JsonWebSocketMessages]] algebra. */
trait JsonWebSocketsTestSuite[T <: JsonWebSocketsTestApi] extends WebSocketsTestSuite[T] {

  def jsonWebSocketsTestSuite() = {

    "WebSockets with JSON messages" should {

      "exchange JSON messages" in {
        exchange(client.jsonWebSocket, (), Seq(User("Alice", 41), User("Bob", 9)), 2).map {
          result =>
            result.replies shouldEqual Seq(User("Alice", 42), User("Bob", 10))
        }
      }
    }
  }
}
