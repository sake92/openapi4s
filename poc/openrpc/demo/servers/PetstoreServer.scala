// The generated stub, with the TODOs filled in by hand (what a user would do).
package petstore.server

import ba.sake.tupson.{*, given}
import jsonrpc.{*, given}
import petstore.{PetstoreErrors, PetstoreMethod}
import petstore.models.*
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicInteger
import scala.jdk.CollectionConverters.*

class PetstoreServer(onCreated: (Int, String) => Unit) {
  private val pets = ConcurrentHashMap[Int, Pet]()
  private val ids = AtomicInteger(0)

  /** Handles one request or notification. Returns the JSON-RPC `result`, built with `RpcResult(value)`. Throw
    * [[RpcException]] for an error response.
    */
  def handle(method: String, params: Option[Json]): Json = {
    val m = PetstoreMethod.fromWireName(method).getOrElse(throw RpcException(RpcError.methodNotFound(method)))
    m match {
      case PetstoreMethod.ListPets =>
        val p = RpcParams.reader(params, ParamStructure.Either, "limit")
        val limit = p.optional[Int]("limit")
        if limit.exists(_ > 100) then throw RpcException(PetstoreErrors.PetsBusy)
        RpcResult(pets.values.asScala.toSeq.sortBy(_.id).take(limit.getOrElse(100)))
      case PetstoreMethod.CreatePet =>
        val p = RpcParams.reader(params, ParamStructure.Either, "newPetName", "newPetTag")
        val newPetName = p.required[String]("newPetName")
        val newPetTag = p.optional[String]("newPetTag")
        Thread.sleep(scala.util.Random.between(10, 80)) // so responses come back out of order
        val id = ids.incrementAndGet()
        pets.put(id, Pet(id, newPetName, newPetTag))
        onCreated(id, newPetName)
        RpcResult(id)
      case PetstoreMethod.GetPet =>
        val p = RpcParams.reader(params, ParamStructure.Either, "petId")
        val petId = p.required[Int]("petId")
        val pet = Option(pets.get(petId)).getOrElse(throw RpcException(RpcError(-32001, s"pet $petId not found")))
        RpcResult(pet)
    }
  }
}
