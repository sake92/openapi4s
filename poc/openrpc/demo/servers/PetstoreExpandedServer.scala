// The generated stub, with the TODOs filled in by hand (what a user would do).
package petstoreexpanded.server

import ba.sake.tupson.{*, given}
import jsonrpc.{*, given}
import petstoreexpanded.{PetstoreExpandedErrors, PetstoreExpandedMethod}
import petstoreexpanded.models.*
import java.util.concurrent.ConcurrentHashMap
import scala.jdk.CollectionConverters.*

class PetstoreExpandedServer {
  private val pets = ConcurrentHashMap[Int, Pet]()

  /** Handles one request or notification. Returns the JSON-RPC `result`, built with `RpcResult(value)`. Throw
    * [[RpcException]] for an error response.
    */
  def handle(method: String, params: Option[Json]): Json = {
    val m = PetstoreExpandedMethod.fromWireName(method).getOrElse(throw RpcException(RpcError.methodNotFound(method)))
    m match {
      case PetstoreExpandedMethod.GetPets =>
        val p = RpcParams.reader(params, ParamStructure.Either, "tags", "limit")
        val tags = p.optional[Seq[String]]("tags")
        val limit = p.optional[Int]("limit")
        RpcResult(
          pets.values.asScala.toSeq
            .sortBy(_.id)
            .filter(p => tags.forall(ts => p.tag.exists(ts.contains)))
            .take(limit.getOrElse(100))
        )
      case PetstoreExpandedMethod.CreatePet =>
        val p = RpcParams.reader(params, ParamStructure.Either, "newPet")
        val newPet = p.optional[NewPet]("newPet")
        val np = newPet.getOrElse(throw RpcException(RpcError.invalidParams("newPet is required")))
        val pet = Pet(pets.size + 1, np.name, np.tag)
        pets.put(pet.id, pet)
        RpcResult(pet)
      case PetstoreExpandedMethod.GetPetById =>
        val p = RpcParams.reader(params, ParamStructure.Either, "id")
        val id = p.required[Int]("id")
        RpcResult(Option(pets.get(id)).getOrElse(throw RpcException(RpcError(-32001, s"pet $id not found"))))
      case PetstoreExpandedMethod.DeletePetById =>
        val p = RpcParams.reader(params, ParamStructure.Either, "id")
        val id = p.required[Int]("id")
        pets.remove(id)
        Json.Obj(scala.collection.immutable.VectorMap("deleted" -> Json.Num(id.toString)))
    }
  }
}
