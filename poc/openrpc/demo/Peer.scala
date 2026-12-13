package demo

import java.io.{BufferedReader, InputStream, InputStreamReader, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap}
import java.util.concurrent.atomic.AtomicLong
import scala.collection.immutable.VectorMap
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal
import ba.sake.tupson.*
import jsonrpc.{RpcError, RpcException}

/** USER CODE, not generated: one end of a JSON-RPC 2.0 connection, newline-delimited JSON over a byte stream.
  *
  *   - `request` matches a generated client's `send`; `handle` matches a generated server's `handle`
  *   - both directions on one connection: either side can send requests/notifications
  *   - many calls in flight at once (correlated by `id`); each incoming one runs on its own virtual thread
  */
final class Peer(
    in: InputStream,
    out: OutputStream,
    handle: (String, Option[Json]) => Json = (method, _) => throw RpcException(RpcError.methodNotFound(method)),
    trace: Option[String => Unit] = None
) extends AutoCloseable {

  private val nextId = AtomicLong(1)
  private val pending = ConcurrentHashMap[String, CompletableFuture[Either[RpcError, Json]]]()
  @volatile private var closed = false

  Thread.ofVirtual().name("jsonrpc-reader").start(() => readLoop())

  /** Sends a request and blocks until its response. Throws [[RpcException]] for an error response. */
  def request(method: String, params: Option[Json]): Json = {
    val id = nextId.getAndIncrement().toString
    val response = CompletableFuture[Either[RpcError, Json]]()
    pending.put(id, response)
    if closed then response.complete(Left(RpcError.internalError("connection closed")))
    else write(message("id" -> Some(Json.Num(id)), "method" -> Some(Json.Str(method)), "params" -> params))
    response.join().fold(e => throw RpcException(e), identity)
  }

  /** Sends a notification: no id, no response. */
  def notify(method: String, params: Option[Json]): Unit =
    write(message("method" -> Some(Json.Str(method)), "params" -> params))

  override def close(): Unit = { closed = true; in.close(); out.close() }

  /* ---- incoming ---- */

  private def readLoop(): Unit = {
    val reader = BufferedReader(InputStreamReader(in, UTF_8))
    try {
      var line = reader.readLine()
      while line != null do {
        if line.nonEmpty then {
          trace.foreach(_(s"<-- $line"))
          receive(line)
        }
        line = reader.readLine()
      }
    } catch { case NonFatal(_) if closed => () }
    finally {
      closed = true
      pending.values.asScala.foreach(_.complete(Left(RpcError.internalError("connection closed"))))
    }
  }

  private def receive(line: String): Unit =
    try
      line.parseJson[Json] match {
        case Json.Obj(f) =>
          (f.get("method"), f.get("id")) match {
            case (Some(Json.Str(method)), id) => // request (has id) or notification (no id)
              Thread.ofVirtual().start { () =>
                val result =
                  try Right(handle(method, f.get("params")))
                  catch {
                    case e: RpcException => Left(e.error)
                    case NonFatal(e)     => Left(RpcError.internalError(e.toString))
                  }
                id.foreach(respond(_, result))
              }
            case (None, Some(id)) => // response to one of our requests
              val result = f.get("error") match {
                case Some(err) => Left(RpcError.fromJson(err))
                case None      => Right(f.getOrElse("result", Json.Null))
              }
              Option(pending.remove(idKey(id))).foreach(_.complete(result))
            case _ => respond(f.getOrElse("id", Json.Null), Left(RpcError.invalidRequest("no method")))
          }
        case _ => respond(Json.Null, Left(RpcError.invalidRequest("expected an object (batches not supported)")))
      }
    catch { case NonFatal(e) => respond(Json.Null, Left(RpcError.parseError(e.getMessage))) }

  private def idKey(id: Json): String = id match {
    case Json.Num(raw) => raw
    case Json.Str(s)   => s
    case other         => other.toJson()
  }

  /* ---- wire ---- */

  private def respond(id: Json, result: Either[RpcError, Json]): Unit =
    write(result match {
      case Right(value) => message("id" -> Some(id), "result" -> Some(value))
      case Left(error)  => message("id" -> Some(id), "error" -> Some(error.toJson))
    })

  private def message(fields: (String, Option[Json])*): Json =
    Json.Obj(VectorMap("jsonrpc" -> Json.Str("2.0")) ++ fields.collect { case (k, Some(v)) => k -> v })

  private def write(json: Json): Unit = {
    val line = json.toJson()
    trace.foreach(_(s"--> $line"))
    out.synchronized {
      out.write(line.getBytes(UTF_8))
      out.write('\n')
      out.flush()
    }
  }
}
