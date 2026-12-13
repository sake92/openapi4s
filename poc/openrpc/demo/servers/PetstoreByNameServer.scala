// The generated stub, with the TODOs filled in by hand (what a user would do).
package petstorebyname.server

import ba.sake.tupson.{*, given}
import jsonrpc.{*, given}
import petstorebyname.{PetstoreByNameErrors, PetstoreByNameMethod}
import petstorebyname.models.*

class PetstoreByNameServer {

  /** Handles one request or notification. Returns the JSON-RPC `result`, built with `RpcResult(value)`. Throw
    * [[RpcException]] for an error response.
    */
  def handle(method: String, params: Option[Json]): Json = {
    val m = PetstoreByNameMethod.fromWireName(method).getOrElse(throw RpcException(RpcError.methodNotFound(method)))
    m match {
      case PetstoreByNameMethod.ListPets =>
        val p = RpcParams.reader(params, ParamStructure.ByName, "limit")
        val limit = p.optional[Int]("limit")
        RpcResult(Seq(Pet(1, "fluffy")).take(limit.getOrElse(10)))
      case PetstoreByNameMethod.CreatePet =>
        RpcParams.reader(params, ParamStructure.ByName)
        RpcResult(())
      case PetstoreByNameMethod.GetPet =>
        val p = RpcParams.reader(params, ParamStructure.ByPosition, "petId")
        val petId = p.required[String]("petId")
        RpcResult(Seq(Pet(petId.toInt, "fluffy")))
    }
  }
}
