import java.nio.file.Files
import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*
import ba.sake.tupson.{given, *}
import ba.sake.ekser.*
import features.models.*
import features.clients.{DefaultClient, PetsClient, Servers, StoreClient}
import features.servers.{DefaultServer, Errors, PetsServer, StoreServer}

/** Runs the generated clients and servers over a Unix socket. */
object OpenRpcFeaturesCheck {

  def main(args: Array[String]): Unit = {
    assert(Servers.server1 == "http://localhost:8181/rpc")
    assert(Errors.petNotFound == RpcError(-32001, "Pet not found"))
    assert(Errors.busy == RpcError(-32050, "Busy"))
    checkClients()
    checkServers()
    println("ALL OK")
  }

  /** The generated clients against a hand-written server that records what they send. */
  private def checkClients(): Unit = {
    val received = ConcurrentLinkedQueue[String]()
    val routes = RpcRoutes { case method =>
      received.add(s"$method ${RpcContext.current.params.map(_.toJson()).getOrElse("-")}")
      method match {
        case "pets/list"   => RpcResult(Seq(Pet(1, "Rex", Patch.Set(PetStatus.available))))
        case "pets/get"    => RpcResult(Pet(7, "Tom"))
        case "pets.create" => RpcResult(42L)
        case "ping"        => RpcResult("pong")
        case _             => Json.Null
      }
    }
    withPeer(RpcHandler(routes)) { peer =>
      val pets = PetsClient(peer)
      assert(pets.petsList() == Seq(Pet(1, "Rex", Patch.Set(PetStatus.available))))
      pets.petsList(limit = Some(5), sort = Some("desc"))
      assert(pets.petsGet(7) == Pet(7, "Tom"))
      assert(pets.petsCreate("Rex", owner = Some((name = "Ann", email = Patch.Keep))) == 42L)
      pets.petsCreate("Tom", `type` = Some("cat"))
      pets.petsAdopted(3)
      StoreClient(peer).storeReset()
      assert(DefaultClient(peer).ping() == "pong")
      awaitSize(received, 8)
    }
    val expected = Set(
      // a param that may be left out is left out when None; collections are always sent
      """pets/list {"tags":[]}""",
      """pets/list {"limit":5,"tags":[],"sort":"desc"}""",
      // paramStructure by-position
      """pets/get [7]""",
      // inline object param as a named tuple; Patch.Keep fields are left out
      """pets.create {"name":"Rex","owner":{"name":"Ann"}}""",
      """pets.create {"name":"Tom","type":"cat"}""",
      // a notification
      """pets_adopted {"petId":3}""",
      """store/reset -""",
      """ping -"""
    )
    val got = received.asScala.toSet
    assert(got == expected, s"got:\n${got.mkString("\n")}")
  }

  /** The generated server stubs: params are decoded, then the body says what's missing. */
  private def checkServers(): Unit = {
    val routes = RpcRoutes.merge(Seq(PetsServer().routes, StoreServer().routes, DefaultServer().routes))
    withPeer(RpcHandler(routes)) { peer =>
      def errorOf(method: String, params: Option[Json]): RpcError =
        try { peer.request(method, params); throw AssertionError(s"$method should fail") }
        catch { case e: RpcException => e.error }

      val notImplemented = errorOf("pets/get", RpcParams.byPosition(RpcParams.encode(7)))
      assert(
        notImplemented == RpcError(RpcError.NotImplementedCode, "Not implemented: TODO: return Pet"),
        notImplemented
      )
      // params with defaults may all be left out
      assert(errorOf("pets/list", None).message == "Not implemented: TODO: return Seq[Pet]")
      // params are decoded before the stub's body runs
      assert(errorOf("pets/get", RpcParams.byName("bogus" -> RpcParams.encode(1))).code == RpcError.InvalidParamsCode)
      assert(
        errorOf("pets/list", RpcParams.byName("sort" -> RpcParams.encode("up"))).code == RpcError.InvalidParamsCode
      )
      assert(errorOf("store/reset", None).message == "Not implemented: TODO: return null")
      assert(errorOf("nope", None).code == RpcError.MethodNotFoundCode)
    }
  }

  private def withPeer(handler: RpcHandler)(body: Peer => Unit): Unit = {
    val socket = Files.createTempDirectory("openrpc-check").resolve("rpc.sock")
    val server = UnixSocket.serve(socket)(conn => Peer(conn, handler))
    val peer = Peer(UnixSocket.connect(socket))
    try body(peer)
    finally { peer.close(); server.close() }
  }

  // notifications are handled on their own threads, so they may arrive after later requests
  private def awaitSize(queue: ConcurrentLinkedQueue[String], size: Int): Unit = {
    val deadline = System.currentTimeMillis() + 5000
    while (queue.size < size && System.currentTimeMillis() < deadline) Thread.sleep(10)
    assert(queue.size == size, s"expected $size calls, got ${queue.asScala.mkString("\n")}")
  }
}
