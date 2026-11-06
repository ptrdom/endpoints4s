package endpoints4s.openapi

import endpoints4s.algebra
import endpoints4s.openapi.model.{Info, OpenApi}
import org.scalatest.wordspec.AnyWordSpec

class WebSocketsTest extends AnyWordSpec {

  object WebSocketsDocs
      extends algebra.WebSocketsWithHandshakeHeadersTestApi
      with algebra.JsonWebSocketsFromSchemasTestApi
      with Endpoints
      with WebSocketsWithHandshakeHeaders
      with JsonWebSocketMessages {

    val documentedWebSocket: WebSocketEndpoint[Seq[String], Option[String], String, String] =
      webSocketEndpoint(
        webSocketHandshakeRequest(path / "ws" / "documented")
          .addSubprotocols(offeredSubprotocols(Some("Offered subprotocols"))),
        webSocketHandshakeResponse.addSubprotocol(
          selectedSubprotocol(Some("Selected subprotocol"))
        ),
        textWebSocketMessage,
        textWebSocketMessage,
        docs = EndpointDocs()
          .withSummary(Some("Documented WebSocket"))
          .withDescription(Some("A documented WebSocket endpoint"))
      )

    val documentation: ujson.Value =
      ujson.read(
        OpenApi.stringEncoder.encode(
          openApi(Info("WebSockets", "1.0"))(
            greetingWebSocket,
            binaryEchoWebSocket,
            subprotocolWebSocket,
            headersWebSocket,
            jsonWebSocket,
            guardedWebSocket,
            responseHeadersWebSocket,
            tokenWebSocket,
            documentedWebSocket
          )
        )
      )
  }

  def operation(path: String): ujson.Value =
    WebSocketsDocs.documentation("paths")(path)("get")

  "WebSocket endpoints" should {

    "be documented as a GET operation with a 101 response" in {
      val greeting = operation("/ws/greeting")
      assert(greeting("responses").obj.keySet.contains("101"))
      assert(greeting("responses")("101")("description").str == "Switching Protocols")
      assert(greeting("parameters").arr.map(_("name").str) == Seq("name"))
    }

    "describe their messages in the x-websocket extension" in {
      assert(
        operation("/ws/greeting")("x-websocket") == ujson.Obj(
          "clientMessages" -> ujson
            .Obj("type" -> "text", "schema" -> ujson.Obj("type" -> "string")),
          "serverMessages" -> ujson.Obj("type" -> "text", "schema" -> ujson.Obj("type" -> "string"))
        )
      )
      assert(
        operation("/ws/binary-echo")("x-websocket")("clientMessages") == ujson.Obj(
          "type" -> "binary",
          "schema" -> ujson.Obj("type" -> "string", "format" -> "binary")
        )
      )
    }

    "document the subprotocols as Sec-WebSocket-Protocol headers" in {
      val subprotocol = operation("/ws/subprotocol")
      assert(
        subprotocol("parameters").arr.map { p =>
          (p("name").str, p("in").str, p.obj.get("required").exists(_.bool))
        } == Seq(("Sec-WebSocket-Protocol", "header", false))
      )
      assert(
        subprotocol("responses")("101")("headers").obj.keySet == Set("Sec-WebSocket-Protocol")
      )
      val greeting = operation("/ws/greeting")
      assert(!greeting("responses")("101").obj.contains("headers"))
      // Transforming the subprotocols does not change their documentation
      val token = operation("/ws/token")
      assert(token("parameters").arr.map(_("name").str) == Seq("Sec-WebSocket-Protocol"))
      assert(token("responses")("101")("headers").obj.keySet == Set("Sec-WebSocket-Protocol"))
    }

    "use the documentation of the endpoint and of the subprotocols" in {
      val documented = operation("/ws/documented")
      assert(documented("summary").str == "Documented WebSocket")
      assert(documented("description").str == "A documented WebSocket endpoint")
      assert(documented("parameters")(0)("description").str == "Offered subprotocols")
      assert(
        documented("responses")("101")("headers")("Sec-WebSocket-Protocol")("description").str ==
          "Selected subprotocol"
      )
      assert(documented.obj.contains("x-websocket"))
    }

    "document the headers of the opening handshake" in {
      val parameters = operation("/ws/headers/{prefix}")("parameters").arr
      assert(
        parameters.map(p => (p("name").str, p("in").str)) == Seq(
          "prefix" -> "path",
          "X-Suffix" -> "header"
        )
      )
    }

    "document JSON messages with references to the components" in {
      val reference = ujson.Obj("$ref" -> "#/components/schemas/WebSocketUser")
      assert(
        operation("/ws/json")("x-websocket")("clientMessages") == ujson.Obj(
          "type" -> "text",
          "contentType" -> "application/json",
          "schema" -> reference
        )
      )
      assert(
        WebSocketsDocs.documentation("components")("schemas").obj.keySet.contains("WebSocketUser")
      )
    }

    "document the rejections of the opening handshake" in {
      val responses = operation("/ws/guarded")("responses")
      assert(responses.obj.keySet.contains("101"))
      assert(responses.obj.keySet.contains("403"))
      assert(responses("403")("headers").obj.keySet == Set("X-Rejection-Reason"))
    }

    "document the headers of the opening handshake response" in {
      assert(
        operation("/ws/response-headers")("responses")("101")("headers").obj.keySet ==
          Set("X-Session")
      )
    }

    "keep the extension when security requirements are added" in {
      val secured =
        WebSocketsDocs.greetingWebSocket.withSecurityRequirements()
      assert(
        secured.item.operations("get").extensions.contains("x-websocket")
      )
    }

    "keep the extension and the message schemas when the endpoint is transformed" in {
      val documented = WebSocketsDocs.mapEndpointDocs(
        WebSocketsDocs.mapEndpointRequest[Unit, Unit, Unit](
          WebSocketsDocs.jsonWebSocket,
          request => request
        ),
        _.withSummary(Some("JSON WebSocket"))
      )
      val operation = documented.item.operations("get")
      assert(operation.summary == Some("JSON WebSocket"))
      assert(operation.extensions.contains("x-websocket"))
      assert(documented.additionalSchemas.nonEmpty)
    }
  }
}
