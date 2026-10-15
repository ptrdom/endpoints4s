package endpoints4s.http4s.server

import java.net.ServerSocket
import cats.effect.IO
import endpoints4s.{Invalid, Valid}
import endpoints4s.algebra.server.{
  BasicAuthenticationTestSuite,
  DecodedUrl,
  EndpointsTestSuite,
  JsonEntitiesFromSchemasTestSuite,
  SumTypedEntitiesTestSuite,
  TextEntitiesTestSuite,
  WebSocketsWithHandshakeHeadersTestSuite,
  JsonWebSocketsTestSuite
}
import org.http4s.server.Router
import org.http4s.server.websocket.WebSocketBuilder2
import org.apache.pekko.http.scaladsl.model.ws.TextMessage
import org.http4s.{HttpApp, HttpRoutes, Uri}
import org.http4s.blaze.server.BlazeServerBuilder
import endpoints4s.algebra.server.AssetsTestSuite
import cats.effect.unsafe.implicits.global

class ServerInterpreterTest
    extends EndpointsTestSuite[EndpointsTestApi]
    with BasicAuthenticationTestSuite[EndpointsTestApi]
    with JsonEntitiesFromSchemasTestSuite[EndpointsTestApi]
    with TextEntitiesTestSuite[EndpointsTestApi]
    with SumTypedEntitiesTestSuite[EndpointsTestApi]
    with AssetsTestSuite[EndpointsTestApi]
    with WebSocketsWithHandshakeHeadersTestSuite[EndpointsTestApi]
    with JsonWebSocketsTestSuite[EndpointsTestApi]
    with AssetsResourcesTest {

  val serverApi = new EndpointsTestApi

  def invalidMessageCloseCode: Option[Int] = Some(1007)

  def webSocketMessageDecodingErrors(): Seq[String] =
    serverApi.webSocketMessageDecodingErrors.toArray(Array.empty[String]).toList

  def decodeUrl[A](url: serverApi.Url[A])(rawValue: String): DecodedUrl[A] = {
    val uri =
      Uri.fromString(rawValue).getOrElse(sys.error(s"Illegal URI: $rawValue"))

    url.decodeUrl(uri) match {
      case None                  => DecodedUrl.NotMatched
      case Some(Invalid(errors)) => DecodedUrl.Malformed(errors)
      case Some(Valid(a))        => DecodedUrl.Matched(a)
    }
  }

  private def serveGeneralEndpoint[Req, Resp](
      endpoint: serverApi.Endpoint[Req, Resp],
      request2response: Req => Resp
  )(runTests: Int => Unit): Unit =
    serveManyEndpoints(EndpointWithImplementation(endpoint, request2response))(runTests)

  def assetsResources(pathPrefix: Option[String]) =
    serverApi.assetsResources(pathPrefix)

  def serveAssetsEndpoint(
      endpoint: serverApi.Endpoint[
        serverApi.AssetRequest,
        serverApi.AssetResponse
      ],
      response: => serverApi.AssetResponse
  )(runTests: Int => Unit): Unit =
    serveGeneralEndpoint(endpoint, (_: Any) => response)(runTests)

  def serveEndpoint[Req, Resp](
      endpoint: serverApi.Endpoint[Req, Resp],
      response: => Resp
  )(runTests: Int => Unit): Unit =
    serveGeneralEndpoint(endpoint, (_: Any) => response)(runTests)

  def serveIdentityEndpoint[Resp](
      endpoint: serverApi.Endpoint[Resp, Resp]
  )(runTests: Int => Unit): Unit =
    serveGeneralEndpoint(endpoint, identity[Resp])(runTests)

  def serveManyEndpoints(endpoints: EndpointWithImplementation*)(runTests: Int => Unit): Unit = {
    val service = HttpRoutes.of[IO](
      serverApi.routesFromEndpoints(endpoints.map(e => e.endpoint.implementedBy(e.impl)): _*)
    )
    serveHttpWebSocketApp(_ => Router("/" -> service).orNotFound)(runTests)
  }

  def serveWebSocketEndpointWithHandshake[A, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, B, C, S],
      select: A => B,
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit = {
    val route = endpoint.implementedWithHandshake { a =>
      val pipe: fs2.Pipe[IO, C, S] = _.map(reply(a, _))
      (select(a), pipe)
    }
    serveHttpWebSocketApp(webSocketBuilder =>
      HttpRoutes.of[IO](serverApi.webSocketRoutesFromEndpoints(webSocketBuilder)(route)).orNotFound
    )(runTests)
  }
  def serveRejectableWebSocketEndpoint[A, R, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Either[R, B], C, S],
      accept: A => Either[R, B],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit = {
    val route = endpoint.implementedWithRejection { a =>
      val pipe: fs2.Pipe[IO, C, S] = _.map(reply(a, _))
      accept(a).map(b => (b, pipe))
    }
    serveHttpWebSocketApp(webSocketBuilder =>
      HttpRoutes.of[IO](serverApi.webSocketRoutesFromEndpoints(webSocketBuilder)(route)).orNotFound
    )(runTests)
  }

  private def serveHttpWebSocketApp(
      httpWebSocketApp: WebSocketBuilder2[IO] => HttpApp[IO]
  )(runTests: Int => Unit): Unit = {
    val port = {
      val socket = new ServerSocket(0)
      try socket.getLocalPort
      finally if (socket != null) socket.close()
    }

    val server =
      BlazeServerBuilder[IO]
        .bindHttp(port, "localhost")
        .withHttpWebSocketApp(httpWebSocketApp)
    server.resource.use(_ => IO(runTests(port))).unsafeRunSync()
  }

  "webSocketRoutesFromEndpoints" should {
    "combine WebSocket routes with the routes of other endpoints" in {
      val echo = serverApi.echoWebSocket.implementedBy(_ => identity)
      val greeting = serverApi.greetingWebSocket.implementedBy(name => _.map(m => s"$m, $name!"))
      val http = serverApi.smokeEndpoint.implementedBy(_ => "ok")
      serveHttpWebSocketApp(webSocketBuilder =>
        HttpRoutes
          .of[IO](
            serverApi.routesFromEndpoints(
              http,
              serverApi.webSocketRoutesFromEndpoints(webSocketBuilder)(echo, greeting)
            )
          )
          .orNotFound
      ) { port =>
        val echoed = exchange(s"ws://localhost:$port/ws/echo", Seq(TextMessage("foo")), 1)
        val greeted =
          exchange(s"ws://localhost:$port/ws/greeting?name=Bob", Seq(TextMessage("Hi")), 1)
        whenReady(echoed.zip(greeted)) { case (echoed, greeted) =>
          text(echoed.replies) shouldEqual Seq("foo")
          text(greeted.replies) shouldEqual Seq("Hi, Bob!")
          ()
        }
      }
    }
  }

  "webSocketRouteWithRequest" should {
    "give access to the opening handshake request" in {
      val route = serverApi.webSocketRouteWithRequest { request =>
        val origin = request.headers.get(org.typelevel.ci.CIString("Origin")).map(_.head.value)
        serverApi.echoWebSocket.implementedBy(_ => _.map(m => s"$m from ${origin.getOrElse("?")}"))
      }
      serveHttpWebSocketApp(webSocketBuilder =>
        HttpRoutes
          .of[IO](serverApi.webSocketRoutesFromEndpoints(webSocketBuilder)(route))
          .orNotFound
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
  }
}
