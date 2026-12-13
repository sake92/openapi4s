// The generated stub, with the TODOs filled in by hand (what a user would do).
package simplemath.server

import ba.sake.tupson.{*, given}
import jsonrpc.{*, given}
import simplemath.{SimpleMathErrors, SimpleMathMethod}
import simplemath.models.*

class SimpleMathServer {

  /** Handles one request or notification. Returns the JSON-RPC `result`, built with `RpcResult(value)`. Throw
    * [[RpcException]] for an error response.
    */
  def handle(method: String, params: Option[Json]): Json = {
    val m = SimpleMathMethod.fromWireName(method).getOrElse(throw RpcException(RpcError.methodNotFound(method)))
    m match {
      case SimpleMathMethod.Addition =>
        val p = RpcParams.reader(params, ParamStructure.Either, "a", "b")
        val a = p.optional[Int]("a")
        val b = p.optional[Int]("b")
        RpcResult(a.getOrElse(0) + b.getOrElse(0))
      case SimpleMathMethod.Subtraction =>
        val p = RpcParams.reader(params, ParamStructure.Either, "a", "b")
        val a = p.optional[Int]("a")
        val b = p.optional[Int]("b")
        RpcResult(a.getOrElse(0) - b.getOrElse(0))
    }
  }
}
