package endpoints4s.algebra.server

import endpoints4s.algebra.{
  JsonWebSocketsTestApi,
  User,
  WebSocketsTestApi,
  WebSocketsWithHandshakeHeadersTestApi
}
import org.apache.pekko.http.scaladsl.model.headers.RawHeader
import org.apache.pekko.http.scaladsl.model.ws.{
  BinaryMessage,
  InvalidUpgradeResponse,
  Message,
  PeerClosedConnectionException,
  TextMessage,
  ValidUpgrade,
  WebSocketRequest
}
import org.apache.pekko.http.scaladsl.model.{HttpRequest, StatusCodes}
import org.apache.pekko.stream.scaladsl.{Flow, Keep, Sink, Source}
import org.apache.pekko.util.ByteString

import java.io.{BufferedInputStream, EOFException}
import java.net.Socket
import java.nio.charset.StandardCharsets
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.{Future, blocking}

/** Outcome of a WebSocket exchange performed by the server test suites
  *
  * @param status      Status code of the opening handshake response
  * @param subprotocol Subprotocol selected by the server, if any (as seen by the client)
  * @param replies     Messages received from the server (empty if the handshake failed)
  * @param closeCode   Status code of the closing handshake, if the server closed the
  *                    connection with an error status code
  * @param headers     Headers of the opening handshake response (lower case names)
  * @param closeReason Reason of the closing handshake, if the server closed the connection
  *                    with an error status code
  */
case class WebSocketExchange(
    status: Int,
    subprotocol: Option[String],
    replies: Seq[Message],
    closeCode: Option[Int] = None,
    headers: Map[String, String] = Map.empty,
    closeReason: Option[String] = None
)

trait WebSocketsTestSuite[T <: WebSocketsTestApi] extends ServerTestBase[T] {

  /** Serves the WebSocket `endpoint` with an implementation that answers the opening
    * handshake with `select(a)`, and that replies to each message `c` sent by the client with
    * `reply(a, c)`, where `a` is the information carried by the opening handshake request.
    */
  def serveWebSocketEndpointWithHandshake[A, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, B, C, S],
      select: A => B,
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit

  /** Serves the WebSocket `endpoint` with an implementation that rejects the opening handshake
    * when `accept(a)` returns `Left(r)`, and otherwise accepts it with the value `b` returned
    * in `Right(b)`, and replies to each message `c` sent by the client with `reply(a, c)`
    * (with the server interpreter operation dedicated to endpoints that can be rejected).
    */
  def serveRejectableWebSocketEndpoint[A, R, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Either[R, B], C, S],
      accept: A => Either[R, B],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit

  /** Same as [[serveWebSocketEndpoint]], but with the server interpreter operation that takes
    * an asynchronous (or effectful) implementation
    */
  def serveWebSocketEndpointAsync[A, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Unit, C, S],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit

  /** Same as [[serveWebSocketEndpointWithHandshake]], but with the server interpreter operation
    * that takes an asynchronous (or effectful) implementation. `select` is called by the
    * asynchronous computation, so that the computation fails if `select` throws an exception.
    */
  def serveWebSocketEndpointWithHandshakeAsync[A, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, B, C, S],
      select: A => B,
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit

  /** Same as [[serveRejectableWebSocketEndpoint]], but with the server interpreter operation
    * that takes an asynchronous (or effectful) implementation
    */
  def serveRejectableWebSocketEndpointAsync[A, R, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Either[R, B], C, S],
      accept: A => Either[R, B],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit

  /** Serves the WebSocket `endpoint` with an implementation that reads the value of the header
    * `headerName` of the opening handshake request (which is not described by the endpoint),
    * and that replies to each message `c` with `reply(a, value, c)`
    */
  def serveWebSocketEndpointWithRequestHeader[A, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Unit, C, S],
      headerName: String,
      reply: (A, Option[String], C) => S
  )(runTests: Int => Unit): Unit

  /** Serves the WebSocket `webSocketEndpoint` (see [[serveWebSocketEndpoint]]) along with the
    * regular endpoint `httpEndpoint`, implemented by `httpImplementation`
    */
  def serveWebSocketAndHttpEndpoints[A, C, S, Req, Resp](
      webSocketEndpoint: serverApi.WebSocketEndpoint[A, Unit, C, S],
      reply: (A, C) => S,
      httpEndpoint: serverApi.Endpoint[Req, Resp],
      httpImplementation: Req => Resp
  )(runTests: Int => Unit): Unit

  /** Status code of the closing handshake when a message sent by the client can not be
    * decoded, or `None` if the server closes the connection normally
    */
  def invalidMessageCloseCode: Option[Int]

  /** The errors passed to `handleWebSocketMessageDecodingError` so far */
  def webSocketMessageDecodingErrors(): Seq[String]

  /** Serves a WebSocket `endpoint` whose opening handshake response carries no information */
  def serveWebSocketEndpoint[A, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Unit, C, S],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit =
    serveWebSocketEndpointWithHandshake[A, Unit, C, S](endpoint, (_: A) => (), reply)(runTests)

  /** Opens a WebSocket connection, sends the `messages`, and waits for `expectedReplies`
    * messages from the server (or for the server to close the connection), and then closes
    * the connection.
    */
  def exchange(
      uri: String,
      messages: Seq[Message],
      expectedReplies: Int,
      subprotocols: Seq[String] = Nil,
      headers: Seq[(String, String)] = Nil
  ): Future[WebSocketExchange] = {
    // Keep the received messages if the server closes the connection with an error
    val received = new ConcurrentLinkedQueue[Message]()
    val receive =
      Flow[Message]
        .mapAsync(1) {
          case text: TextMessage     => text.toStrict(patienceConfig.timeout)
          case binary: BinaryMessage => binary.toStrict(patienceConfig.timeout)
        }
        .take(expectedReplies.toLong)
        .toMat(Sink.foreach { (message: Message) => received.add(message); () })(Keep.right)
    // Keep the connection open after the messages have been sent, until the replies are received
    val send = Source(messages.toList).concat(Source.maybe[Message])
    val (upgrade, replies) =
      httpClient.singleWebSocketRequest(
        WebSocketRequest(
          uri,
          headers.map { case (name, value) => RawHeader(name, value) }.toList,
          subprotocols.toList
        ),
        Flow.fromSinkAndSourceCoupledMat(receive, send)(Keep.left)
      )
    upgrade.flatMap {
      case ValidUpgrade(response, subprotocol) =>
        replies
          .map(_ => Option.empty[PeerClosedConnectionException])
          .recover { case closed: PeerClosedConnectionException => Some(closed) }
          .map { closed =>
            WebSocketExchange(
              response.status.intValue(),
              subprotocol,
              received.toArray(Array.empty[Message]).toList,
              closed.map(_.closeCode),
              response.headers.map(h => (h.lowercaseName(), h.value())).toMap,
              closed.map(_.closeReason)
            )
          }
      case InvalidUpgradeResponse(response, _) =>
        // Pekko HTTP does not expose the body of the response
        Future.successful(
          WebSocketExchange(
            response.status.intValue(),
            None,
            Nil,
            headers = response.headers.map(h => (h.lowercaseName(), h.value())).toMap
          )
        )
    }
  }

  def text(messages: Seq[Message]): Seq[String] =
    messages.collect { case TextMessage.Strict(text) => text }

  def bytes(messages: Seq[Message]): Seq[List[Byte]] =
    messages.collect { case BinaryMessage.Strict(bytes) => bytes.toList }

  /** Sends an opening handshake request over a plain socket, and returns the status code and
    * the body of the response. Used to read the body of rejected opening handshakes, which
    * the Pekko HTTP client does not expose.
    */
  def rawHandshake(port: Int, pathAndQuery: String): Future[(Int, String)] =
    Future {
      blocking {
        val socket = new Socket("localhost", port)
        try {
          socket.setSoTimeout(patienceConfig.timeout.toMillis.toInt)
          val request =
            s"GET $pathAndQuery HTTP/1.1\r\n" +
              s"Host: localhost:$port\r\n" +
              "Upgrade: websocket\r\n" +
              "Connection: Upgrade\r\n" +
              "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n" +
              "Sec-WebSocket-Version: 13\r\n\r\n"
          socket.getOutputStream.write(request.getBytes(StandardCharsets.US_ASCII))
          socket.getOutputStream.flush()
          val in = new BufferedInputStream(socket.getInputStream)
          def readLine(): String = {
            val line = new StringBuilder
            var char = in.read()
            while (char != -1 && char != '\n') {
              if (char != '\r') line.append(char.toChar)
              char = in.read()
            }
            line.toString
          }
          def readBytes(length: Int): Array[Byte] = {
            val bytes = new Array[Byte](length)
            var read = 0
            while (read < length) {
              val n = in.read(bytes, read, length - read)
              if (n == -1) throw new EOFException("Incomplete response body")
              read += n
            }
            bytes
          }
          def readChunks(): Array[Byte] = {
            val size = Integer.parseInt(readLine().takeWhile(_ != ';').trim, 16)
            if (size == 0) Array.empty
            else {
              val chunk = readBytes(size)
              readLine() // End of the chunk
              chunk ++ readChunks()
            }
          }
          val status = readLine().split(' ')(1).toInt
          val headers =
            Iterator
              .continually(readLine())
              .takeWhile(_.nonEmpty)
              .map { line =>
                val (name, value) = line.splitAt(line.indexOf(':'))
                (name.trim.toLowerCase, value.drop(1).trim)
              }
              .toMap
          val body =
            headers.get("content-length") match {
              case Some(length)                                                 => readBytes(length.toInt)
              case None if headers.get("transfer-encoding").contains("chunked") => readChunks()
              case None                                                         => Array.empty[Byte]
            }
          (status, new String(body, StandardCharsets.UTF_8))
        } finally socket.close()
      }
    }

  "WebSocket endpoints" should {

    "exchange text messages" in {
      serveWebSocketEndpoint[Unit, String, String](serverApi.echoWebSocket, (_, s) => s) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/echo",
          Seq(TextMessage("foo"), TextMessage("bar")),
          expectedReplies = 2
        )
        whenReady(result) { result =>
          result.status shouldEqual StatusCodes.SwitchingProtocols.intValue
          text(result.replies) shouldEqual Seq("foo", "bar")
          result.subprotocol shouldEqual None
          ()
        }
      }
    }

    "exchange binary messages" in {
      serveWebSocketEndpoint[Unit, Array[Byte], Array[Byte]](
        serverApi.binaryEchoWebSocket,
        (_, bytes) => bytes.reverse
      ) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/binary-echo",
          Seq(BinaryMessage(ByteString(1, 2)), BinaryMessage(ByteString(3))),
          expectedReplies = 2
        )
        whenReady(result) { result =>
          result.replies.collect { case BinaryMessage.Strict(bytes) => bytes.toList } shouldEqual
            Seq(List[Byte](2, 1), List[Byte](3))
          ()
        }
      }
    }

    "decode the URL of the opening handshake" in {
      serveWebSocketEndpoint[String, String, String](
        serverApi.greetingWebSocket,
        (name, s) => s"$s, $name!"
      ) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/greeting?name=J%C3%A9r%C3%B4me",
          Seq(TextMessage("Hello")),
          expectedReplies = 1
        )
        whenReady(result) { result =>
          text(result.replies) shouldEqual Seq("Hello, Jérôme!")
          ()
        }
      }
    }

    "reject an opening handshake with an invalid URL" in {
      serveWebSocketEndpoint[String, String, String](
        serverApi.greetingWebSocket,
        (name, s) => s"$s, $name!"
      ) { port =>
        val result =
          exchange(s"ws://localhost:$port/ws/greeting", Seq(TextMessage("Hello")), 1)
        whenReady(result) { result =>
          result.status shouldEqual StatusCodes.BadRequest.intValue
          ()
        }
      }
    }

    "reject requests that are not WebSocket opening handshakes, without calling the implementation" in {
      val calls = new AtomicInteger(0)
      serveWebSocketEndpointWithHandshake[Unit, Unit, String, String](
        serverApi.echoWebSocket,
        _ => { calls.incrementAndGet(); () },
        (_, s) => s
      ) { port =>
        whenReady(send(HttpRequest(uri = s"http://localhost:$port/ws/echo"))) {
          case (response, _) =>
            response.status.isFailure() shouldBe true
            calls.get() shouldEqual 0
            ()
        }
      }
    }

    "encode and decode messages" in {
      serveWebSocketEndpoint[Unit, Int, Int](serverApi.incrementWebSocket, (_, n) => n + 1) {
        port =>
          val result = exchange(
            s"ws://localhost:$port/ws/increment",
            Seq(TextMessage("1"), TextMessage("41")),
            expectedReplies = 2
          )
          whenReady(result) { result =>
            text(result.replies) shouldEqual Seq("2", "42")
            ()
          }
      }
    }

    "close the connection when a message can not be decoded" in {
      serveWebSocketEndpoint[Unit, Int, Int](serverApi.incrementWebSocket, (_, n) => n + 1) {
        port =>
          val result = exchange(
            s"ws://localhost:$port/ws/increment",
            Seq(TextMessage("1"), TextMessage("one"), TextMessage("2")),
            expectedReplies = 3
          )
          whenReady(result) { result =>
            text(result.replies) shouldEqual Seq("2")
            result.closeCode shouldEqual invalidMessageCloseCode
            webSocketMessageDecodingErrors() should contain("Invalid integer: one")
            ()
          }
      }
    }

    "decode the offered subprotocols in order, and encode the selected subprotocol" in {
      serveWebSocketEndpointWithHandshake[Seq[String], Option[String], String, String](
        serverApi.subprotocolWebSocket,
        _.lastOption,
        (offered, _) => offered.mkString(",")
      ) { port =>
        val uri = s"ws://localhost:$port/ws/subprotocol"
        val offered = exchange(uri, Seq(TextMessage("foo")), 1, subprotocols = Seq("b", "a"))
        val none = exchange(uri, Seq(TextMessage("foo")), 1)
        whenReady(offered.zip(none)) { case (offered, none) =>
          offered.subprotocol shouldEqual Some("a")
          text(offered.replies) shouldEqual Seq("b,a")
          none.subprotocol shouldEqual None
          text(none.replies) shouldEqual Seq("")
          ()
        }
      }
    }

    "decode subprotocols offered in several header lines" in {
      serveWebSocketEndpointWithHandshake[Seq[String], Option[String], String, String](
        serverApi.subprotocolWebSocket,
        _.headOption,
        (offered, _) => offered.mkString(",")
      ) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/subprotocol",
          Seq(TextMessage("foo")),
          1,
          subprotocols = Seq("c"),
          headers = Seq("Sec-WebSocket-Protocol" -> "b, a")
        )
        whenReady(result) { result =>
          result.subprotocol shouldEqual Some("c")
          text(result.replies) shouldEqual Seq("c,b,a")
          ()
        }
      }
    }

    "accept or reject the opening handshake" in {
      serveRejectableWebSocketEndpoint[String, String, Unit, String, String](
        serverApi.guardedWebSocket,
        token => if (token == "secret") Right(()) else Left("Invalid token"),
        (_, s) => s
      ) { port =>
        val accepted =
          exchange(s"ws://localhost:$port/ws/guarded?token=secret", Seq(TextMessage("foo")), 1)
        val rejected =
          exchange(s"ws://localhost:$port/ws/guarded?token=wrong", Seq(TextMessage("foo")), 1)
        whenReady(accepted.zip(rejected)) { case (accepted, rejected) =>
          accepted.status shouldEqual StatusCodes.SwitchingProtocols.intValue
          text(accepted.replies) shouldEqual Seq("foo")
          rejected.status shouldEqual StatusCodes.Forbidden.intValue
          rejected.headers.get("x-rejection-reason") shouldEqual Some("Invalid token")
          ()
        }
      }
    }

    "decode custom subprotocols" in {
      serveWebSocketEndpoint[String, String, String](
        serverApi.tokenWebSocket,
        (token, s) => s"$token:$s"
      ) { port =>
        val uri = s"ws://localhost:$port/ws/token"
        val valid = exchange(
          uri,
          Seq(TextMessage("foo")),
          1,
          subprotocols = Seq("endpoints4s", "token.secret")
        )
        val invalid = exchange(uri, Seq(TextMessage("foo")), 1, subprotocols = Seq("other"))
        val none = exchange(uri, Seq(TextMessage("foo")), 1)
        whenReady(valid.zip(invalid).zip(none)) { case ((valid, invalid), none) =>
          valid.subprotocol shouldEqual Some("endpoints4s")
          text(valid.replies) shouldEqual Seq("secret:foo")
          invalid.status shouldEqual StatusCodes.BadRequest.intValue
          none.status shouldEqual StatusCodes.BadRequest.intValue
          ()
        }
      }
    }

    "decode fragmented messages" in {
      serveWebSocketEndpoint[Unit, String, String](serverApi.echoWebSocket, (_, s) => s) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/echo",
          Seq(TextMessage(Source(List("fo", "o", "bar"))), TextMessage("baz")),
          expectedReplies = 2
        )
        whenReady(result) { result =>
          text(result.replies) shouldEqual Seq("foobar", "baz")
          ()
        }
      }
      serveWebSocketEndpoint[Unit, Array[Byte], Array[Byte]](
        serverApi.binaryEchoWebSocket,
        (_, bytes) => bytes.reverse
      ) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/binary-echo",
          Seq(BinaryMessage(Source(List(ByteString(1, 2), ByteString(3))))),
          expectedReplies = 1
        )
        whenReady(result) { result =>
          bytes(result.replies) shouldEqual Seq(List[Byte](3, 2, 1))
          ()
        }
      }
    }

    "close the connection when a message is not of the expected type" in {
      serveWebSocketEndpoint[Unit, String, String](serverApi.echoWebSocket, (_, s) => s) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/echo",
          Seq(TextMessage("foo"), BinaryMessage(ByteString(1)), TextMessage("bar")),
          expectedReplies = 3
        )
        whenReady(result) { result =>
          text(result.replies) shouldEqual Seq("foo")
          result.closeCode shouldEqual invalidMessageCloseCode
          webSocketMessageDecodingErrors() should contain("Expected a text message")
          ()
        }
      }
    }

    "close the connection with a reason that fits in a close frame" in {
      serveWebSocketEndpoint[Unit, String, String](serverApi.invalidMessageWebSocket, (_, s) => s) {
        port =>
          val result =
            exchange(s"ws://localhost:$port/ws/invalid", Seq(TextMessage("foo")), 1)
          whenReady(result) { result =>
            result.closeCode shouldEqual invalidMessageCloseCode
            // The reason of a close frame can not be longer than 123 bytes, so the decoding
            // error (200 bytes) is truncated, without splitting a character
            if (invalidMessageCloseCode.isDefined) {
              result.closeReason shouldEqual Some("é" * 61)
            } else result.closeReason shouldEqual None
            ()
          }
      }
    }

    "implement endpoints asynchronously" in {
      serveWebSocketEndpointAsync[String, String, String](
        serverApi.greetingWebSocket,
        (name, s) => s"$s, $name!"
      ) { port =>
        val result =
          exchange(s"ws://localhost:$port/ws/greeting?name=Alice", Seq(TextMessage("Hi")), 1)
        whenReady(result) { result =>
          text(result.replies) shouldEqual Seq("Hi, Alice!")
          ()
        }
      }
      serveWebSocketEndpointWithHandshakeAsync[Seq[String], Option[String], String, String](
        serverApi.subprotocolWebSocket,
        _.lastOption,
        (offered, _) => offered.mkString(",")
      ) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/subprotocol",
          Seq(TextMessage("foo")),
          1,
          subprotocols = Seq("b", "a")
        )
        whenReady(result) { result =>
          result.subprotocol shouldEqual Some("a")
          text(result.replies) shouldEqual Seq("b,a")
          ()
        }
      }
      serveRejectableWebSocketEndpointAsync[String, String, Unit, String, String](
        serverApi.guardedWebSocket,
        token => if (token == "secret") Right(()) else Left("Invalid token"),
        (_, s) => s
      ) { port =>
        val accepted =
          exchange(s"ws://localhost:$port/ws/guarded?token=secret", Seq(TextMessage("foo")), 1)
        val rejected =
          exchange(s"ws://localhost:$port/ws/guarded?token=wrong", Seq(TextMessage("foo")), 1)
        whenReady(accepted.zip(rejected)) { case (accepted, rejected) =>
          text(accepted.replies) shouldEqual Seq("foo")
          rejected.status shouldEqual StatusCodes.Forbidden.intValue
          rejected.headers.get("x-rejection-reason") shouldEqual Some("Invalid token")
          ()
        }
      }
    }

    "reject the opening handshake with a server error when the implementation fails" in {
      val failing: Unit => Unit = _ => throw new Exception("Implementation failure")
      serveWebSocketEndpointWithHandshake[Unit, Unit, String, String](
        serverApi.echoWebSocket,
        failing,
        (_, s) => s
      ) { port =>
        whenReady(exchange(s"ws://localhost:$port/ws/echo", Seq(TextMessage("foo")), 1)) { result =>
          result.status shouldEqual StatusCodes.InternalServerError.intValue
          ()
        }
      }
      serveWebSocketEndpointWithHandshakeAsync[Unit, Unit, String, String](
        serverApi.echoWebSocket,
        failing,
        (_, s) => s
      ) { port =>
        whenReady(exchange(s"ws://localhost:$port/ws/echo", Seq(TextMessage("foo")), 1)) { result =>
          result.status shouldEqual StatusCodes.InternalServerError.intValue
          ()
        }
      }
    }

    "send the body of the rejection of the opening handshake" in {
      serveRejectableWebSocketEndpoint[String, String, Unit, String, String](
        serverApi.guardedWithBodyWebSocket,
        token => if (token == "secret") Right(()) else Left("Invalid token"),
        (_, s) => s
      ) { port =>
        whenReady(rawHandshake(port, "/ws/guarded-with-body?token=wrong")) { case (status, body) =>
          status shouldEqual StatusCodes.Forbidden.intValue
          body shouldEqual "Invalid token"
          ()
        }
      }
    }

    "reject the opening handshake with rejections combined with orElse, or select a subprotocol" in {
      serveRejectableWebSocketEndpoint[
        (String, Seq[String]),
        Either[String, Unit],
        Option[String],
        String,
        String
      ](
        serverApi.guardedSubprotocolWebSocket,
        {
          case ("secret", offered) => Right(offered.lastOption)
          case ("anonymous", _)    => Left(Right(()))
          case _                   => Left(Left("Invalid token"))
        },
        (_, s) => s
      ) { port =>
        val uri = s"ws://localhost:$port/ws/guarded-alternatives"
        val accepted =
          exchange(s"$uri?token=secret", Seq(TextMessage("foo")), 1, subprotocols = Seq("b", "a"))
        val unauthorized = exchange(s"$uri?token=anonymous", Nil, 0)
        val forbidden = exchange(s"$uri?token=wrong", Nil, 0)
        whenReady(accepted.zip(unauthorized).zip(forbidden)) {
          case ((accepted, unauthorized), forbidden) =>
            accepted.subprotocol shouldEqual Some("a")
            text(accepted.replies) shouldEqual Seq("foo")
            unauthorized.status shouldEqual StatusCodes.Unauthorized.intValue
            forbidden.status shouldEqual StatusCodes.Forbidden.intValue
            forbidden.headers.get("x-rejection-reason") shouldEqual Some("Invalid token")
            ()
        }
      }
    }

    "reject the opening handshake with rejections added by successive orRejection" in {
      serveRejectableWebSocketEndpoint[String, String, Either[Unit, Unit], String, String](
        serverApi.nestedGuardedWebSocket,
        {
          case "secret"    => Right(Right(()))
          case "anonymous" => Right(Left(()))
          case _           => Left("Invalid token")
        },
        (_, s) => s
      ) { port =>
        val uri = s"ws://localhost:$port/ws/guarded-alternatives"
        val accepted = exchange(s"$uri?token=secret", Seq(TextMessage("foo")), 1)
        val unauthorized = exchange(s"$uri?token=anonymous", Nil, 0)
        val forbidden = exchange(s"$uri?token=wrong", Nil, 0)
        whenReady(accepted.zip(unauthorized).zip(forbidden)) {
          case ((accepted, unauthorized), forbidden) =>
            text(accepted.replies) shouldEqual Seq("foo")
            unauthorized.status shouldEqual StatusCodes.Unauthorized.intValue
            forbidden.status shouldEqual StatusCodes.Forbidden.intValue
            ()
        }
      }
    }

    "give access to the parts of the opening handshake request not described by the endpoint" in {
      serveWebSocketEndpointWithRequestHeader[Unit, String, String](
        serverApi.echoWebSocket,
        "Origin",
        (_, origin, s) => s"$s from ${origin.getOrElse("?")}"
      ) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/echo",
          Seq(TextMessage("foo")),
          1,
          headers = Seq("Origin" -> "https://example.com")
        )
        whenReady(result) { result =>
          text(result.replies) shouldEqual Seq("foo from https://example.com")
          ()
        }
      }
    }

    "serve WebSocket endpoints along with other endpoints" in {
      serveWebSocketAndHttpEndpoints[String, String, String, Unit, String](
        serverApi.greetingWebSocket,
        (name, s) => s"$s, $name!",
        serverApi.webSocketsHttpEndpoint,
        _ => "ok"
      ) { port =>
        val webSocket =
          exchange(s"ws://localhost:$port/ws/greeting?name=Bob", Seq(TextMessage("Hi")), 1)
        val http = sendAndDecodeEntityAsText(HttpRequest(uri = s"http://localhost:$port/ws-http"))
        whenReady(webSocket.zip(http)) { case (webSocket, (_, entity)) =>
          text(webSocket.replies) shouldEqual Seq("Hi, Bob!")
          entity shouldEqual "ok"
          ()
        }
      }
    }
  }

}

trait WebSocketsWithHandshakeHeadersTestSuite[T <: WebSocketsWithHandshakeHeadersTestApi]
    extends WebSocketsTestSuite[T] {

  "WebSocket endpoints with handshake headers" should {

    "decode the headers of the opening handshake" in {
      serveWebSocketEndpoint[(String, String), String, String](
        serverApi.headersWebSocket,
        { case ((prefix, suffix), s) => s"$prefix$s$suffix" }
      ) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/headers/%3C",
          Seq(TextMessage("foo")),
          1,
          headers = Seq("X-Suffix" -> ">")
        )
        whenReady(result) { result =>
          text(result.replies) shouldEqual Seq("<foo>")
          ()
        }
      }
    }

    "decode the headers and the subprotocols of the opening handshake" in {
      serveWebSocketEndpointWithHandshake[(String, String, Seq[String]), Option[
        String
      ], String, String](
        serverApi.headersAndSubprotocolsWebSocket,
        { case (_, _, offered) => offered.headOption },
        { case ((prefix, suffix, offered), s) => s"$prefix$s$suffix:${offered.mkString(",")}" }
      ) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/headers-and-subprotocols/%3C",
          Seq(TextMessage("foo")),
          1,
          subprotocols = Seq("b", "a"),
          headers = Seq("X-Suffix" -> ">")
        )
        whenReady(result) { result =>
          result.subprotocol shouldEqual Some("b")
          text(result.replies) shouldEqual Seq("<foo>:b,a")
          ()
        }
      }
    }

    "encode the headers of the opening handshake response" in {
      serveWebSocketEndpointWithHandshake[Unit, String, String, String](
        serverApi.responseHeadersWebSocket,
        _ => "session-1",
        (_, s) => s
      ) { port =>
        val result =
          exchange(s"ws://localhost:$port/ws/response-headers", Seq(TextMessage("foo")), 1)
        whenReady(result) { result =>
          result.headers.get("x-session") shouldEqual Some("session-1")
          text(result.replies) shouldEqual Seq("foo")
          ()
        }
      }
    }

    "reject an opening handshake with missing headers" in {
      serveWebSocketEndpoint[(String, String), String, String](
        serverApi.headersWebSocket,
        { case ((prefix, suffix), s) => s"$prefix$s$suffix" }
      ) { port =>
        val result = exchange(s"ws://localhost:$port/ws/headers/foo", Seq(TextMessage("foo")), 1)
        whenReady(result) { result =>
          result.status shouldEqual StatusCodes.BadRequest.intValue
          ()
        }
      }
    }
  }
}

trait JsonWebSocketsTestSuite[T <: JsonWebSocketsTestApi] extends WebSocketsTestSuite[T] {

  "WebSocket endpoints with JSON messages" should {

    "exchange JSON messages" in {
      serveWebSocketEndpoint[Unit, User, User](
        serverApi.jsonWebSocket,
        (_, user) => user.copy(age = user.age + 1)
      ) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/json",
          Seq(TextMessage("""{"name":"Alice","age":41}""")),
          1
        )
        whenReady(result) { result =>
          val replies = text(result.replies)
          replies.size shouldEqual 1
          replies.head should (include(""""name":"Alice"""") and include(""""age":42"""))
          ()
        }
      }
    }

    "close the connection when a message does not contain a valid JSON document" in {
      serveWebSocketEndpoint[Unit, User, User](
        serverApi.jsonWebSocket,
        (_, user) => user.copy(age = user.age + 1)
      ) { port =>
        val result = exchange(
          s"ws://localhost:$port/ws/json",
          Seq(TextMessage("not json"), TextMessage("""{"name":"Alice","age":41}""")),
          2
        )
        whenReady(result) { result =>
          text(result.replies) shouldEqual Nil
          result.closeCode shouldEqual invalidMessageCloseCode
          ()
        }
      }
    }
  }
}
