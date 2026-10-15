package endpoints4s.http4s.client

import cats.effect.Resource
import cats.implicits._
import endpoints4s.algebra.Documentation
import endpoints4s.{Invalid, PartialInvariantFunctor, Tupler, Valid, Validated, algebra}
import fs2.{Pipe, Stream}
import org.http4s.client.websocket.{
  WSClientHighLevel,
  WSConnectionHighLevel,
  WSDataFrame,
  WSFrame,
  WSRequest
}
import org.http4s.{Header, Headers, Method, Uri}
import org.typelevel.ci._
import scodec.bits.ByteVector

/** Failure of the opening handshake of a WebSocket connection
  *
  * @param message Description of the failure
  * @param cause   Underlying error, if any
  */
class WebSocketHandshakeException(message: String, cause: Throwable = null)
    extends Exception(s"WebSocket opening handshake failed: $message", cause)

/** Failure to decode a message sent by the server
  *
  * @param errors Decoding errors
  */
class WebSocketMessageDecodingException(val errors: Seq[String])
    extends Exception(s"Invalid WebSocket message: ${errors.mkString(". ")}")

/** Interpreter for the [[algebra.WebSockets]] algebra in the [[endpoints4s.http4s.client]]
  * family.
  *
  * Connecting to a WebSocket endpoint returns a `Resource` of [[WebSocketConnection]]:
  *
  * {{{
  *   chat("general").use { connection =>
  *     connection.send("Hello") >> connection.receive
  *   }
  * }}}
  *
  * @group interpreters
  */
trait WebSockets extends algebra.WebSockets with EndpointsWithCustomErrors {

  /** The client used to open WebSocket connections (e.g. `JdkWSClient` from
    * http4s-jdk-http-client on the JVM, or `WebSocketClient` from http4s-dom in web browsers).
    * Its base URL is made of [[authority]] and [[scheme]], where the scheme `http` is replaced
    * with `ws`, and `https` with `wss`.
    */
  def webSocketClient: WSClientHighLevel[Effect]

  /** Decodes values of type `A` from complete (non-fragmented) data frames, and encodes them
    * into data frames.
    */
  trait WebSocketMessage[A] {
    def decode(frame: WSDataFrame): Validated[A]
    def encode(a: A): WSDataFrame
  }

  implicit lazy val webSocketMessagePartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketMessage] =
    new PartialInvariantFunctor[WebSocketMessage] {
      def xmapPartial[A, B](
          fa: WebSocketMessage[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketMessage[B] =
        new WebSocketMessage[B] {
          def decode(frame: WSDataFrame): Validated[B] = fa.decode(frame).flatMap(f)
          def encode(b: B): WSDataFrame = fa.encode(g(b))
        }
    }

  lazy val textWebSocketMessage: WebSocketMessage[String] =
    new WebSocketMessage[String] {
      def decode(frame: WSDataFrame): Validated[String] =
        frame match {
          case WSFrame.Text(text, _) => Valid(text)
          case _                     => Invalid("Expected a text message")
        }
      def encode(text: String): WSDataFrame = WSFrame.Text(text)
    }

  lazy val binaryWebSocketMessage: WebSocketMessage[Array[Byte]] =
    new WebSocketMessage[Array[Byte]] {
      def decode(frame: WSDataFrame): Validated[Array[Byte]] =
        frame match {
          case WSFrame.Binary(bytes, _) => Valid(bytes.toArray)
          case _                        => Invalid("Expected a binary message")
        }
      def encode(bytes: Array[Byte]): WSDataFrame = WSFrame.Binary(ByteVector(bytes))
    }

  /** Encodes values of type `A` into the subprotocols offered by the client */
  trait WebSocketOfferedSubprotocols[A] {
    def encode(a: A): Seq[String]
  }

  implicit lazy val webSocketOfferedSubprotocolsPartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketOfferedSubprotocols] =
    new PartialInvariantFunctor[WebSocketOfferedSubprotocols] {
      def xmapPartial[A, B](
          fa: WebSocketOfferedSubprotocols[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketOfferedSubprotocols[B] =
        b => fa.encode(g(b))
    }

  def offeredSubprotocols(docs: Documentation = None): WebSocketOfferedSubprotocols[Seq[String]] =
    offered => offered

  /** Decodes values of type `A` from the subprotocol selected by the server */
  trait WebSocketSelectedSubprotocol[A] {
    def decode(selected: Option[String]): Validated[A]
  }

  implicit lazy val webSocketSelectedSubprotocolPartialInvariantFunctor
      : PartialInvariantFunctor[WebSocketSelectedSubprotocol] =
    new PartialInvariantFunctor[WebSocketSelectedSubprotocol] {
      def xmapPartial[A, B](
          fa: WebSocketSelectedSubprotocol[A],
          f: A => Validated[B],
          g: B => A
      ): WebSocketSelectedSubprotocol[B] =
        selected => fa.decode(selected).flatMap(f)
    }

  def selectedSubprotocol(
      docs: Documentation = None
  ): WebSocketSelectedSubprotocol[Option[String]] =
    selected => Valid(selected)

  /** Encodes values of type `A` into an opening handshake request */
  trait WebSocketHandshakeRequest[A] {
    def encode(a: A): WSRequest
  }

  def webSocketHandshakeRequest[A](url: Url[A]): WebSocketHandshakeRequest[A] = { a =>
    val (path, query) = url.encodeUrl(a)
    val webSocketScheme =
      if (scheme == Uri.Scheme.http) Uri.Scheme.unsafeFromString("ws")
      else if (scheme == Uri.Scheme.https) Uri.Scheme.unsafeFromString("wss")
      else scheme
    WSRequest(Uri(Some(webSocketScheme), Some(authority), path, query), Headers.empty, Method.GET)
  }

  def addWebSocketHandshakeRequestSubprotocols[A, P](
      request: WebSocketHandshakeRequest[A],
      subprotocols: WebSocketOfferedSubprotocols[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeRequest[tupler.Out] =
    new WebSocketHandshakeRequest[tupler.Out] {
      def encode(out: tupler.Out): WSRequest = {
        val (a, p) = tupler.unapply(out)
        val wsRequest = request.encode(a)
        // One header per subprotocol, as expected by JdkWSClient and http4s-dom
        wsRequest.withHeaders(
          wsRequest.headers ++ Headers(
            subprotocols.encode(p).map(Header.Raw(ci"Sec-WebSocket-Protocol", _)).toList
          )
        )
      }
    }

  /** Decodes values of type `A` from the subprotocol selected by the server (the http4s
    * WebSocket client does not expose the other headers of the opening handshake response).
    */
  trait WebSocketHandshakeResponse[A] {
    def decode(subprotocol: Option[String]): Validated[A]
  }

  lazy val webSocketHandshakeResponse: WebSocketHandshakeResponse[Unit] = _ => Valid(())

  def addWebSocketHandshakeResponseSubprotocol[A, P](
      response: WebSocketHandshakeResponse[A],
      subprotocol: WebSocketSelectedSubprotocol[P]
  )(implicit tupler: Tupler[A, P]): WebSocketHandshakeResponse[tupler.Out] =
    new WebSocketHandshakeResponse[tupler.Out] {
      def decode(selected: Option[String]): Validated[tupler.Out] =
        response.decode(selected).zip(subprotocol.decode(selected))
    }

  /** Rejections of the opening handshake can not be decoded: the http4s WebSocket client does
    * not expose the response of a rejected opening handshake, so the connection fails instead.
    */
  def addWebSocketHandshakeResponseRejection[A, R](
      response: WebSocketHandshakeResponse[A],
      rejection: Response[R]
  ): WebSocketHandshakeResponse[Either[R, A]] =
    selected => response.decode(selected).map(Right(_))

  /** An opened WebSocket connection
    *
    * @param handshake Information carried by the opening handshake response
    * @tparam B Type of information carried by the opening handshake response
    * @tparam C Type of messages sent by the client
    * @tparam S Type of messages sent by the server
    */
  class WebSocketConnection[B, C, S] private[client] (
      val handshake: B,
      val underlying: WSConnectionHighLevel[Effect],
      clientMessage: WebSocketMessage[C],
      serverMessage: WebSocketMessage[S]
  ) {

    /** Sends a message to the server */
    def send(c: C): Effect[Unit] = underlying.send(clientMessage.encode(c))

    /** Sends all the messages of a stream to the server */
    def sendPipe: Pipe[Effect, C, Unit] = _.map(clientMessage.encode).through(underlying.sendPipe)

    /** Receives the next message sent by the server, or `None` if the connection has been
      * closed. Fails with a [[WebSocketMessageDecodingException]] if the message can not be
      * decoded.
      */
    def receive: Effect[Option[S]] =
      underlying.receive.flatMap(_.traverse(decode))

    /** The stream of messages sent by the server. Fails with a
      * [[WebSocketMessageDecodingException]] if a message can not be decoded.
      */
    def receiveStream: Stream[Effect, S] =
      underlying.receiveStream.evalMap(decode)

    private def decode(frame: WSDataFrame): Effect[S] =
      serverMessage.decode(frame) match {
        case Valid(s)        => effect.pure(s)
        case Invalid(errors) => effect.raiseError(new WebSocketMessageDecodingException(errors))
      }
  }

  /** @param request  Encodes the opening handshake request
    * @param response Decodes the opening handshake response
    */
  class WebSocketEndpoint[A, B, C, S](
      val request: WebSocketHandshakeRequest[A],
      val response: WebSocketHandshakeResponse[B],
      val clientMessage: WebSocketMessage[C],
      val serverMessage: WebSocketMessage[S]
  ) {

    /** Opens a connection to this WebSocket endpoint. The connection is closed when the
      * resource is released.
      *
      * The resource fails to be acquired with a [[WebSocketHandshakeException]] if the
      * connection can not be opened (the underlying error, if any, is its cause), including
      * when the server rejects the opening handshake, or when the selected subprotocol can not
      * be decoded.
      *
      * @param a Information carried by the opening handshake request
      */
    def apply(a: A): Resource[Effect, WebSocketConnection[B, C, S]] =
      webSocketClient
        .connectHighLevel(request.encode(a))
        .attempt
        .evalMap {
          case Left(error) =>
            effect.raiseError[WebSocketConnection[B, C, S]](
              new WebSocketHandshakeException(error.toString, error)
            )
          case Right(connection) =>
            response.decode(connection.subprotocol) match {
              case Valid(b) =>
                effect.pure(new WebSocketConnection(b, connection, clientMessage, serverMessage))
              case Invalid(errors) =>
                effect.raiseError[WebSocketConnection[B, C, S]](
                  new WebSocketHandshakeException(errors.mkString(". "))
                )
            }
        }
  }

  def webSocketEndpoint[A, B, C, S](
      request: WebSocketHandshakeRequest[A],
      response: WebSocketHandshakeResponse[B],
      clientMessage: WebSocketMessage[C],
      serverMessage: WebSocketMessage[S],
      docs: EndpointDocs = EndpointDocs()
  ): WebSocketEndpoint[A, B, C, S] =
    new WebSocketEndpoint(request, response, clientMessage, serverMessage)

}

/** Interpreter for the [[algebra.JsonWebSocketMessages]] algebra in the [[endpoints4s.http4s.client]] family.
  *
  * Requires a JSON entities interpreter (e.g., `JsonEntitiesFromSchemas`) to be mixed in.
  *
  * @group interpreters
  */
trait JsonWebSocketMessages extends algebra.JsonWebSocketMessagesFromCodecs with WebSockets
