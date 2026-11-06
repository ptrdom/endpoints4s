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
import org.http4s.{HttpApp, HttpRoutes, Uri}
import org.typelevel.ci.CIString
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
  )(runTests: Int => Unit): Unit =
    serveWebSocketRoutes(
      endpoint.implementedWithHandshake(a => (select(a), pipe(reply(a, _))))
    )(runTests)

  def serveRejectableWebSocketEndpoint[A, R, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Either[R, B], C, S],
      accept: A => Either[R, B],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit =
    serveWebSocketRoutes(
      endpoint.implementedWithRejection(a => accept(a).map(b => (b, pipe(reply(a, _)))))
    )(runTests)

  def serveWebSocketEndpointAsync[A, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Unit, C, S],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit =
    serveWebSocketRoutes(endpoint.implementedByEffect(a => IO(pipe(reply(a, _)))))(runTests)

  def serveWebSocketEndpointWithHandshakeAsync[A, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, B, C, S],
      select: A => B,
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit =
    serveWebSocketRoutes(
      endpoint.implementedWithHandshakeEffect(a => IO((select(a), pipe(reply(a, _)))))
    )(runTests)

  def serveRejectableWebSocketEndpointAsync[A, R, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Either[R, B], C, S],
      accept: A => Either[R, B],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit =
    serveWebSocketRoutes(
      endpoint.implementedWithRejectionEffect(a => IO(accept(a).map(b => (b, pipe(reply(a, _))))))
    )(runTests)

  def serveWebSocketEndpointWithRequestHeader[A, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Unit, C, S],
      headerName: String,
      reply: (A, Option[String], C) => S
  )(runTests: Int => Unit): Unit =
    serveWebSocketRoutes(
      serverApi.webSocketRouteWithRequest { request =>
        val value = request.headers.get(CIString(headerName)).map(_.head.value)
        endpoint.implementedBy(a => pipe(reply(a, value, _)))
      }
    )(runTests)

  def serveWebSocketAndHttpEndpoints[A, C, S, Req, Resp](
      webSocketEndpoint: serverApi.WebSocketEndpoint[A, Unit, C, S],
      reply: (A, C) => S,
      httpEndpoint: serverApi.Endpoint[Req, Resp],
      httpImplementation: Req => Resp
  )(runTests: Int => Unit): Unit =
    serveHttpWebSocketApp(webSocketBuilder =>
      HttpRoutes
        .of[IO](
          serverApi.routesFromEndpoints(
            httpEndpoint.implementedBy(httpImplementation),
            serverApi.webSocketRoutesFromEndpoints(webSocketBuilder)(
              webSocketEndpoint.implementedBy(a => pipe(reply(a, _)))
            )
          )
        )
        .orNotFound
    )(runTests)

  private def pipe[C, S](reply: C => S): fs2.Pipe[IO, C, S] = _.map(reply)

  private def serveWebSocketRoutes(routes: serverApi.WebSocketRoute*)(runTests: Int => Unit): Unit =
    serveHttpWebSocketApp(webSocketBuilder =>
      HttpRoutes
        .of[IO](serverApi.webSocketRoutesFromEndpoints(webSocketBuilder)(routes: _*))
        .orNotFound
    )(runTests)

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

  // Compile-time checks, which the server test suite can not express
  "WebSocket endpoints" should {
    "be implemented with implementedBy only if their opening handshake response carries no information" in {
      assertCompiles("serverApi.echoWebSocket.implementedBy(_ => identity)")
      assertTypeError("serverApi.subprotocolWebSocket.implementedBy(_ => identity)")
    }
  }
}
