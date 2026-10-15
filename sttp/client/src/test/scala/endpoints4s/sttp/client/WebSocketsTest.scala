package endpoints4s.sttp.client

import _root_.sttp.capabilities.{WebSockets => SttpWebSockets}
import _root_.sttp.client3.SttpBackend
import _root_.sttp.client3.httpclient.HttpClientFutureBackend
import endpoints4s.algebra
import endpoints4s.algebra.client.{WebSocketExchange, WebSocketsWithHandshakeHeadersTestSuite}

import scala.concurrent.Future

class WebSocketsTestClient(
    address: String,
    val webSocketBackend: SttpBackend[Future, SttpWebSockets]
) extends Endpoints(address, webSocketBackend)
    with WebSocketsWithHandshakeHeaders[Future]
    with algebra.WebSocketsWithHandshakeHeadersTestApi

class WebSocketsTestHttpClient
    extends WebSocketsWithHandshakeHeadersTestSuite[WebSocketsTestClient] {

  val backend = HttpClientFutureBackend()

  val client: WebSocketsTestClient =
    new WebSocketsTestClient(s"http://localhost:$stubServerPortHTTP", backend)

  def call[Req, Resp](endpoint: client.Endpoint[Req, Resp], args: Req) =
    endpoint(args)

  // The HttpClient backend does not expose the headers of the opening handshake response
  override def exposesSelectedSubprotocol: Boolean = false

  def exchange[A, B, C, S](
      endpoint: client.WebSocketEndpoint[A, B, C, S],
      a: A,
      messages: Seq[C],
      expectedReplies: Int
  ): Future[WebSocketExchange[B, S]] =
    endpoint(a) { connection =>
      for {
        _ <- messages.foldLeft(Future.unit)((sent, m) => sent.flatMap(_ => connection.send(m)))
        replies <- (1 to expectedReplies).foldLeft(Future.successful(Vector.empty[S])) {
          (replies, _) => replies.flatMap(rs => connection.receive().map(rs :+ _))
        }
      } yield WebSocketExchange(connection.handshake, replies)
    }

  webSocketsTestSuite()
  webSocketsWithHandshakeHeadersTestSuite()

  override def afterAll(): Unit = {
    backend.close()
    super.afterAll()
  }
}
