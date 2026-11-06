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

  /** Whether the client decodes the rejections of the opening handshake with
    * [[exchangeOrRejection]] (otherwise, it fails the connection)
    */
  def decodesHandshakeRejections: Boolean = false

  /** Whether [[exchange]] decodes the rejections of the opening handshake (otherwise, it fails
    * the connection, and only [[exchangeOrRejection]] decodes them, if
    * [[decodesHandshakeRejections]])
    */
  def exchangeDecodesHandshakeRejections: Boolean = false

  /** Whether the client decodes the body of the rejections of the opening handshake
    * (otherwise, it decodes them from an empty body)
    */
  def decodesHandshakeRejectionBodies: Boolean = true

  /** Whether the client decodes the rejections added by an inner `orRejection` (otherwise, it
    * fails the connection)
    */
  def decodesNestedHandshakeRejections: Boolean = true

  /** Opens a connection to the WebSocket `endpoint` with the client interpreter operation
    * dedicated to endpoints that can be rejected, and returns either the rejection of the
    * opening handshake, or the outcome of the exchange (see [[exchange]])
    */
  def exchangeOrRejection[A, R, B, C, S](
      endpoint: client.WebSocketEndpoint[A, Either[R, B], C, S],
      a: A,
      messages: Seq[C],
      expectedReplies: Int
  ): Future[Either[R, WebSocketExchange[B, S]]] = {
    def accepted(result: WebSocketExchange[Either[R, B], S]) =
      result.handshake.map(b => WebSocketExchange(b, result.replies))
    // Find out whether the opening handshake is rejected before sending messages
    exchange(endpoint, a, Nil, 0).flatMap { result =>
      if (result.handshake.isLeft) Future.successful(accepted(result))
      else exchange(endpoint, a, messages, expectedReplies).map(accepted)
    }
  }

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

      if (exchangeDecodesHandshakeRejections) {
        "decode the rejection of the opening handshake when connecting" in {
          exchange(client.guardedWebSocket, "wrong", Nil, 0).map { result =>
            result.handshake shouldEqual Left("Invalid token")
          }
        }
      } else {
        "fail when the server rejects the opening handshake" in {
          failsWith(exchange(client.guardedWebSocket, "wrong", Seq("foo"), 1))(isHandshakeFailure)
        }
      }

      if (decodesHandshakeRejections) {
        "decode the rejection of the opening handshake" in {
          for {
            accepted <- exchangeOrRejection(client.guardedWebSocket, "secret", Seq("foo"), 1)
            rejected <- exchangeOrRejection(client.guardedWebSocket, "wrong", Seq("foo"), 1)
          } yield {
            accepted.map(_.replies) shouldEqual Right(Seq("foo"))
            rejected shouldEqual Left("Invalid token")
          }
        }

        "decode the body of the rejection of the opening handshake" in {
          exchangeOrRejection(client.guardedWithBodyWebSocket, "wrong", Nil, 0).map { rejected =>
            rejected shouldEqual Left(if (decodesHandshakeRejectionBodies) "Invalid token" else "")
          }
        }

        "decode rejections combined with orElse, or the selected subprotocol" in {
          val endpoint = client.guardedSubprotocolWebSocket
          for {
            accepted <- exchangeOrRejection(endpoint, ("secret", Seq("b", "a")), Seq("foo"), 1)
            unauthorized <- exchangeOrRejection(endpoint, ("anonymous", Nil), Nil, 0)
            forbidden <- exchangeOrRejection(endpoint, ("wrong", Nil), Nil, 0)
          } yield {
            accepted.map(_.replies) shouldEqual Right(Seq("foo"))
            accepted.map(_.handshake) shouldEqual
              Right(if (exposesSelectedSubprotocol) Some("a") else None)
            unauthorized shouldEqual Left(Right(()))
            forbidden shouldEqual Left(Left("Invalid token"))
          }
        }

        "decode the rejections added by successive orRejection" in {
          val endpoint = client.nestedGuardedWebSocket
          for {
            accepted <- exchangeOrRejection(endpoint, "secret", Seq("foo"), 1)
            forbidden <- exchangeOrRejection(endpoint, "wrong", Nil, 0)
            _ <-
              if (decodesNestedHandshakeRejections)
                exchangeOrRejection(endpoint, "anonymous", Nil, 0).map { unauthorized =>
                  unauthorized.map(_.handshake) shouldEqual Right(Left(()))
                }
              else
                failsWith(exchangeOrRejection(endpoint, "anonymous", Nil, 0))(isHandshakeFailure)
          } yield {
            accepted.map(_.handshake) shouldEqual Right(Right(()))
            forbidden shouldEqual Left("Invalid token")
          }
        }

        "fail when the rejection of the opening handshake can not be decoded" in {
          // The rejection requires a header that the server does not send
          val invalidRejection = {
            import client._
            webSocketEndpoint(
              webSocketHandshakeRequest(path / "ws" / "guarded" /? qs[String]("token")),
              webSocketHandshakeResponse.orRejection(
                response(Forbidden, emptyResponse, headers = responseHeader("X-Missing"))
              ),
              textWebSocketMessage,
              textWebSocketMessage
            )
          }
          failsWith(exchangeOrRejection(invalidRejection, "wrong", Nil, 0))(isHandshakeFailure)
        }
      } else {
        "fail when the server rejects the opening handshake with rejections combined with orElse" in {
          failsWith(
            exchange(client.guardedSubprotocolWebSocket, ("anonymous", Nil), Seq("foo"), 1)
          )(isHandshakeFailure)
        }
      }

      "receive fragmented messages" in {
        for {
          text <- exchange(client.fragmentedWebSocket, (), Seq("foo", "bar"), 2)
          binary <- exchange(client.binaryFragmentedWebSocket, (), Seq(Array[Byte](1, 2, 3)), 1)
        } yield {
          text.replies shouldEqual Seq("foo", "bar")
          binary.replies.map(_.toList) shouldEqual Seq(List[Byte](1, 2, 3))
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
