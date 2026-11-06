package endpoints4s.pekkohttp.client

import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.http.scaladsl.model.Uri
import org.apache.pekko.stream.Materializer
import org.apache.pekko.stream.scaladsl.{Flow, Keep, Sink, Source}
import org.apache.pekko.testkit.TestKit
import endpoints4s.algebra
import endpoints4s.algebra.ChunkedEntitiesTestApi
import endpoints4s.algebra.ChunkedJsonEntitiesTestApi

import scala.concurrent.{ExecutionContext, Future}
import scala.util.control.NonFatal

class TestClient(settings: EndpointsSettings, val webSocketSettings: WebSocketSettings)(implicit
    EC: ExecutionContext,
    M: Materializer
) extends Endpoints(settings)
    with BasicAuthentication
    with algebra.client.ClientEndpointsTestApi
    with algebra.BasicAuthenticationTestApi
    with algebra.TextEntitiesTestApi
    with algebra.JsonFromCodecTestApi
    with algebra.SumTypedEntitiesTestApi
    with algebra.circe.JsonFromCirceCodecTestApi
    with JsonEntitiesFromCodecs
    with algebra.circe.JsonEntitiesFromCodecs
    with ChunkedJsonEntities
    with ChunkedEntitiesTestApi
    with ChunkedJsonEntitiesTestApi
    with algebra.circe.CounterCodecCirce
    with WebSocketsWithHandshakeHeaders
    with JsonWebSocketMessages
    with algebra.WebSocketsWithHandshakeHeadersTestApi
    with algebra.JsonWebSocketsTestApi {

  def webSocketUserCodec: JsonCodec[algebra.User] = userCodec
}

class PekkoHttpClientEndpointsTest
    extends algebra.client.EndpointsTestSuite[TestClient]
    with algebra.client.BasicAuthTestSuite[TestClient]
    with algebra.client.JsonFromCodecTestSuite[TestClient]
    with algebra.client.TextEntitiesTestSuite[TestClient]
    with algebra.client.SumTypedEntitiesTestSuite[TestClient]
    with algebra.client.ChunkedEntitiesTestSuite[TestClient]
    with algebra.client.ChunkedJsonEntitiesTestSuite[TestClient]
    with algebra.client.WebSocketsWithHandshakeHeadersTestSuite[TestClient]
    with algebra.client.JsonWebSocketsTestSuite[TestClient] {

  implicit val system: ActorSystem = ActorSystem()
  implicit val ec: ExecutionContext = system.dispatcher

  lazy val webSocketSettings: WebSocketSettings =
    WebSocketSettings(
      Uri(s"ws://localhost:$stubServerPortHTTP"),
      PekkoHttpWebSocketExecutor.default
    )

  val client: TestClient = new TestClient(
    EndpointsSettings(
      PekkoHttpRequestExecutor
        .cachedHostConnectionPool("localhost", stubServerPortHTTP)
    ),
    webSocketSettings
  )

  val streamingClient: TestClient = new TestClient(
    EndpointsSettings(
      PekkoHttpRequestExecutor
        .cachedHostConnectionPool("localhost", stubServerPortHTTP)
    ),
    webSocketSettings
  )

  def call[Req, Resp](
      endpoint: client.Endpoint[Req, Resp],
      args: Req
  ): Future[Resp] = endpoint(args)

  def callStreamedEndpoint[A, B](
      endpoint: streamingClient.Endpoint[A, streamingClient.Chunks[B]],
      req: A
  ): Future[Seq[Either[String, B]]] =
    Source
      .futureSource(endpoint(req))
      .map(Right(_))
      .recover { case NonFatal(t) => Left(t.toString) }
      .runWith(Sink.seq)

  def callStreamedEndpoint[A, B](
      endpoint: streamingClient.Endpoint[streamingClient.Chunks[A], B],
      req: Seq[A]
  ): Future[B] =
    endpoint(Source.fromIterator(() => req.iterator))

  override def decodesHandshakeRejections: Boolean = true
  override def exchangeDecodesHandshakeRejections: Boolean = true
  // Pekko HTTP does not expose the body of the response of a rejected opening handshake
  override def decodesHandshakeRejectionBodies: Boolean = false

  def isHandshakeFailure(error: Throwable): Boolean =
    error.isInstanceOf[WebSocketHandshakeException]

  def isMessageDecodingFailure(error: Throwable): Boolean =
    error.isInstanceOf[WebSocketMessageDecodingException]

  def exchange[A, B, C, S](
      endpoint: client.WebSocketEndpoint[A, B, C, S],
      a: A,
      messages: Seq[C],
      expectedReplies: Int
  ): Future[algebra.client.WebSocketExchange[B, S]] = {
    val receive = Flow[S].take(expectedReplies.toLong).toMat(Sink.seq)(Keep.right)
    // Keep the connection open after the messages have been sent, until the replies are received
    val send = Source(messages.toList).concat(Source.maybe[C])
    val (handshake, replies) =
      endpoint(a, Flow.fromSinkAndSourceCoupledMat(receive, send)(Keep.left))
    for {
      handshake <- handshake
      replies <- replies
      _ <-
        if (replies.size == expectedReplies) Future.unit
        else Future.failed(new Exception(s"Connection closed after ${replies.size} replies"))
    } yield algebra.client.WebSocketExchange(handshake, replies)
  }

  clientTestSuite()
  basicAuthSuite()
  jsonFromCodecTestSuite()
  textEntitiesTestSuite()
  sumTypedRequestsTestSuite()
  webSocketsTestSuite()
  webSocketsWithHandshakeHeadersTestSuite()
  jsonWebSocketsTestSuite()

  override def afterAll(): Unit = {
    TestKit.shutdownActorSystem(system)
    super.afterAll()
  }

}
