package endpoints4s.pekkohttp.server

import java.net.ServerSocket
import org.apache.pekko.http.scaladsl.Http
import org.apache.pekko.http.scaladsl.model.{
  HttpEntity,
  HttpRequest,
  HttpResponse,
  Uri,
  StatusCodes => Pekko
}
import org.apache.pekko.http.scaladsl.server.{Directives, Route, RouteConcatenation}
import org.apache.pekko.http.scaladsl.testkit.ScalatestRouteTest
import org.apache.pekko.stream.scaladsl.{Flow, Source}
import endpoints4s.{Invalid, Valid, algebra}
import endpoints4s.algebra.server.DecodedUrl

import scala.concurrent.{Await, Future}
import scala.concurrent.duration.DurationInt

class ServerInterpreterTest
    extends algebra.server.EndpointsTestSuite[EndpointsCodecsTestApi]
    with algebra.server.BasicAuthenticationTestSuite[EndpointsCodecsTestApi]
    with algebra.server.ChunkedJsonEntitiesTestSuite[EndpointsCodecsTestApi]
    with algebra.server.TextEntitiesTestSuite[EndpointsCodecsTestApi]
    with algebra.server.SumTypedEntitiesTestSuite[EndpointsCodecsTestApi]
    with algebra.server.ContentEncodingTestSuite[EndpointsCodecsTestApi]
    with algebra.server.WebSocketsWithHandshakeHeadersTestSuite[EndpointsCodecsTestApi]
    with algebra.server.JsonWebSocketsTestSuite[EndpointsCodecsTestApi]
    with ScalatestRouteTest {

  val serverApi = new EndpointsCodecsTestApi

  // Pekko HTTP can not close the connection with the status code 1007
  def invalidMessageCloseCode: Option[Int] = None

  def webSocketMessageDecodingErrors(): Seq[String] =
    serverApi.webSocketMessageDecodingErrors.toArray(Array.empty[String]).toList

  def serveRoute(route: Route)(runTests: Int => Unit): Unit = {
    val port = {
      val socket = new ServerSocket(0)
      try socket.getLocalPort
      finally if (socket != null) socket.close()
    }
    val serverBinding: Future[Http.ServerBinding] =
      Http().newServerAt("localhost", port).bindFlow(route)

    Await.result(serverBinding, 10.seconds)
    try {
      runTests(port)
    } finally {
      Await.result(serverBinding.flatMap(_.unbind()), 10.seconds)
      ()
    }
  }

  def serveManyEndpoints(endpoints: EndpointWithImplementation*)(runTests: Int => Unit): Unit = {
    val routes = endpoints.map(e => e.endpoint.implementedBy(e.impl))
    serveRoute(RouteConcatenation.concat(routes: _*))(runTests)
  }

  def serveEndpoint[Req, Resp](
      endpoint: serverApi.Endpoint[Req, Resp],
      response: => Resp
  )(runTests: Int => Unit): Unit =
    serveRoute(endpoint.implementedBy(_ => response))(runTests)

  def serveIdentityEndpoint[Resp](
      endpoint: serverApi.Endpoint[Resp, Resp]
  )(runTests: Int => Unit): Unit =
    serveRoute(endpoint.implementedBy(request => request))(runTests)

  def serveStreamedEndpoint[Req, Resp, Mat](
      endpoint: serverApi.Endpoint[Req, serverApi.Chunks[Resp]],
      response: Source[Resp, Mat]
  )(
      runTests: Int => Unit
  ): Unit =
    serveRoute(endpoint.implementedBy(_ => response))(runTests)

  def serveStreamedEndpoint[Req, Resp](
      endpoint: serverApi.Endpoint[serverApi.Chunks[Req], Resp],
      logic: Source[Req, _] => Future[Resp]
  )(
      runTests: Int => Unit
  ): Unit =
    serveRoute(endpoint.implementedByAsync(logic))(runTests)

  def serveWebSocketEndpointWithHandshake[A, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, B, C, S],
      select: A => B,
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit =
    serveRoute(
      endpoint.implementedWithHandshake(a => (select(a), Flow[C].map(reply(a, _))))
    )(runTests)

  def serveRejectableWebSocketEndpoint[A, R, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Either[R, B], C, S],
      accept: A => Either[R, B],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit =
    serveRoute(
      endpoint.implementedWithRejection(a => accept(a).map(b => (b, Flow[C].map(reply(a, _)))))
    )(runTests)

  def serveWebSocketEndpointAsync[A, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Unit, C, S],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit =
    serveRoute(
      endpoint.implementedByAsync(a => Future(Flow[C].map(reply(a, _)))(executionContext))
    )(runTests)

  def serveWebSocketEndpointWithHandshakeAsync[A, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, B, C, S],
      select: A => B,
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit =
    serveRoute(
      endpoint.implementedWithHandshakeAsync(a =>
        Future((select(a), Flow[C].map(reply(a, _))))(executionContext)
      )
    )(runTests)

  def serveRejectableWebSocketEndpointAsync[A, R, B, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Either[R, B], C, S],
      accept: A => Either[R, B],
      reply: (A, C) => S
  )(runTests: Int => Unit): Unit =
    serveRoute(
      endpoint.implementedWithRejectionAsync(a =>
        Future(accept(a).map(b => (b, Flow[C].map(reply(a, _)))))(executionContext)
      )
    )(runTests)

  def serveWebSocketEndpointWithRequestHeader[A, C, S](
      endpoint: serverApi.WebSocketEndpoint[A, Unit, C, S],
      headerName: String,
      reply: (A, Option[String], C) => S
  )(runTests: Int => Unit): Unit =
    serveRoute(
      Directives.extractRequest { request =>
        val value = request.headers.find(_.is(headerName.toLowerCase)).map(_.value())
        endpoint.implementedBy(a => Flow[C].map(reply(a, value, _)))
      }
    )(runTests)

  def serveWebSocketAndHttpEndpoints[A, C, S, Req, Resp](
      webSocketEndpoint: serverApi.WebSocketEndpoint[A, Unit, C, S],
      reply: (A, C) => S,
      httpEndpoint: serverApi.Endpoint[Req, Resp],
      httpImplementation: Req => Resp
  )(runTests: Int => Unit): Unit =
    serveRoute(
      Directives.concat(
        webSocketEndpoint.implementedBy(a => Flow[C].map(reply(a, _))),
        httpEndpoint.implementedBy(httpImplementation)
      )
    )(runTests)

  def decodeUrl[A](url: serverApi.Url[A])(rawValue: String): DecodedUrl[A] = {
    import java.io._

    val directive =
      url.directive
        .map {
          case Valid(a)        => DecodedUrl.Matched(a)
          case Invalid(errors) => DecodedUrl.Malformed(errors)
        }
        .or[Tuple1[DecodedUrl[A]]](Directives.provide(DecodedUrl.NotMatched))

    val route = directive { decodedA => req =>
      val baos = new ByteArrayOutputStream
      val oos = new ObjectOutputStream(baos)
      try {
        oos.writeObject(decodedA)
        val response = HttpResponse(entity = HttpEntity(baos.toByteArray))
        req.complete(response)
      } finally {
        if (baos != null) baos.close()
        if (oos != null) oos.close()
      }
    }
    val request = HttpRequest(uri = Uri(rawValue))
    request ~> route ~> check {
      if (status == Pekko.BadRequest) {
        val s = responseAs[String]
        val errors =
          endpoints4s.ujson.codecs.invalidCodec
            .decode(s)
            .fold(
              _.errors,
              errors =>
                sys.error(
                  s"Unable to parse server response: ${errors.mkString(". ")}"
                )
            )
        DecodedUrl.Malformed(errors)
      } else {
        val bs = responseAs[Array[Byte]]
        val bais = new ByteArrayInputStream(bs)
        val ois = new ObjectInputStream(bais)
        try {
          ois.readObject.asInstanceOf[DecodedUrl[A]]
        } finally {
          if (bais != null) bais.close()
          if (ois != null) ois.close()
        }
      }
    }
  }

  // Compile-time checks, which the server test suite can not express
  "WebSocket endpoints" should {
    "be implemented with implementedBy only if their opening handshake response carries no information" in {
      assertCompiles("serverApi.echoWebSocket.implementedBy(_ => Flow[String])")
      assertTypeError("serverApi.subprotocolWebSocket.implementedBy(_ => Flow[String])")
    }
  }
}
