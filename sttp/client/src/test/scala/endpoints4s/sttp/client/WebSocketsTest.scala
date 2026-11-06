package endpoints4s.sttp.client

import _root_.sttp.capabilities.{WebSockets => SttpWebSockets}
import _root_.sttp.client3.SttpBackend
import _root_.sttp.client3.httpclient.HttpClientFutureBackend
import endpoints4s.{Codec, algebra}
import endpoints4s.algebra.client.{
  JsonWebSocketsTestSuite,
  WebSocketExchange,
  WebSocketsWithHandshakeHeadersTestSuite
}

import scala.concurrent.Future

class WebSocketsTestClient(
    address: String,
    val webSocketBackend: SttpBackend[Future, SttpWebSockets]
) extends Endpoints(address, webSocketBackend)
    with WebSocketsWithHandshakeHeaders[Future]
    with JsonEntitiesFromCodecs[Future]
    with JsonWebSocketMessages[Future]
    with algebra.WebSocketsWithHandshakeHeadersTestApi
    with algebra.JsonWebSocketsFromSchemasTestApi
    with endpoints4s.ujson.JsonSchemas {

  def stringCodec[A](implicit codec: JsonCodec[A]): Codec[String, A] = codec.stringCodec
}

class WebSocketsTestHttpClient
    extends WebSocketsWithHandshakeHeadersTestSuite[WebSocketsTestClient]
    with JsonWebSocketsTestSuite[WebSocketsTestClient] {

  val backend = HttpClientFutureBackend()

  val client: WebSocketsTestClient =
    new WebSocketsTestClient(s"http://localhost:$stubServerPortHTTP", backend)

  def call[Req, Resp](endpoint: client.Endpoint[Req, Resp], args: Req) =
    endpoint(args)

  // The HttpClient backend does not expose the headers of the opening handshake response (see
  // `WebSocketsStubBackendTest` for a backend that does)
  override def exposesSelectedSubprotocol: Boolean = false
  override def exposesHandshakeResponseHeaders: Boolean = false

  override def decodesHandshakeRejections: Boolean = true
  // The HttpClient backend does not expose the body of the response of a rejected opening
  // handshake (see `WebSocketsStubBackendTest` for a backend that does)
  override def decodesHandshakeRejectionBodies: Boolean = false
  // `withRejection` only decodes the rejections of the outermost `orRejection`
  override def decodesNestedHandshakeRejections: Boolean = false

  def isHandshakeFailure(error: Throwable): Boolean =
    error.isInstanceOf[WebSocketHandshakeException]

  def isMessageDecodingFailure(error: Throwable): Boolean =
    error.isInstanceOf[WebSocketMessageDecodingException]

  override def exchangeOrRejection[A, R, B, C, S](
      endpoint: client.WebSocketEndpoint[A, Either[R, B], C, S],
      a: A,
      messages: Seq[C],
      expectedReplies: Int
  ): Future[Either[R, WebSocketExchange[B, S]]] =
    endpoint.withRejection(a)(run(_, messages, expectedReplies))

  def exchange[A, B, C, S](
      endpoint: client.WebSocketEndpoint[A, B, C, S],
      a: A,
      messages: Seq[C],
      expectedReplies: Int
  ): Future[WebSocketExchange[B, S]] =
    endpoint(a)(run(_, messages, expectedReplies))

  private def run[B, C, S](
      connection: client.WebSocketConnection[B, C, S],
      messages: Seq[C],
      expectedReplies: Int
  ): Future[WebSocketExchange[B, S]] =
    for {
      _ <- messages.foldLeft(Future.unit)((sent, m) => sent.flatMap(_ => connection.send(m)))
      replies <- (1 to expectedReplies).foldLeft(Future.successful(Vector.empty[S])) {
        (replies, _) => replies.flatMap(rs => connection.receive().map(rs :+ _))
      }
      _ <- connection.close()
    } yield WebSocketExchange(connection.handshake, replies)

  webSocketsTestSuite()
  webSocketsWithHandshakeHeadersTestSuite()
  jsonWebSocketsTestSuite()

  override def afterAll(): Unit = {
    backend.close()
    super.afterAll()
  }
}
