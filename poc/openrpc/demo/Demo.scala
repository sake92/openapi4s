package demo

import java.nio.channels.{Channels, Pipe}
import java.nio.file.Files
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger
import scala.collection.immutable.VectorMap
import scala.jdk.CollectionConverters.*
import scala.util.Try
import ba.sake.tupson.*
import jsonrpc.{RpcError, RpcException}

def section(title: String): Unit = println(s"\n=== $title ===")
val wire: Option[String => Unit] = Some(line => println(s"   $line"))

/** Expects `body` to fail with a JSON-RPC error. */
def rpcError(body: => Any): RpcError =
  Try(body).failed.get match { case e: RpcException => e.error; case e => throw e }

/** Two peers over in-memory NIO pipes: a client peer (traced) and a server peer. */
def pipePeers(handle: (String, Option[Json]) => Json): Peer = {
  val c2s = Pipe.open(); val s2c = Pipe.open()
  Peer(Channels.newInputStream(c2s.source), Channels.newOutputStream(s2c.sink), handle)
  Peer(Channels.newInputStream(s2c.source), Channels.newOutputStream(c2s.sink), trace = wire)
}

@main def run(): Unit = {

  /* ------------------------------------------------------------ 1 */
  section("1. petstore-openrpc.json over a Unix domain socket")
  import petstore.PetstoreErrors
  import petstore.client.PetstoreClient
  import petstore.server.PetstoreServer

  // server side: one PetstoreServer per connection; it pushes a `log` notification back for every created pet
  val socket = Files.createTempDirectory("openrpc-poc").resolve("petstore.sock")
  val listener = UnixSocket.serve(socket) { conn =>
    var peer: Peer = null
    val server =
      PetstoreServer(onCreated = (id, name) => peer.notify("log", Some(Json.Str(s"created pet $id ($name)"))))
    peer = Peer(conn.in, conn.out, server.handle)
  }

  // client side: the peer handles the server's `log` notifications, the generated client sends through it
  val logs = ConcurrentLinkedQueue[String]()
  val conn = UnixSocket.connect(socket)
  val clientPeer = Peer(
    conn.in,
    conn.out,
    handle = {
      case ("log", Some(Json.Str(msg))) => logs.add(msg); Json.Null
      case (method, _)                  => throw RpcException(RpcError.methodNotFound(method))
    }
  )
  val petClient = PetstoreClient(send = clientPeer.request)

  println("5 concurrent createPet calls on ONE connection:")
  val names = Seq("fluffy", "rex", "tom", "garfield", "nemo")
  val completed = ConcurrentLinkedQueue[String]()
  val ids = names.map(_ => AtomicInteger())
  names
    .zip(ids)
    .map { (name, id) =>
      Thread.ofVirtual().start { () => id.set(petClient.createPet(name, Some("demo"))); completed.add(name) }
    }
    .foreach(_.join())
  println(s"   sent in order:      ${names.mkString(", ")}")
  println(s"   completed in order: ${completed.asScala.mkString(", ")}")
  assert(ids.map(_.get).toSet == (1 to 5).toSet)

  val firstThree = petClient.listPets(limit = Some(3))
  println(s"listPets(3)            = $firstThree")
  assert(firstThree.map(_.id) == Seq(1, 2, 3))

  val pet2 = petClient.getPet(2)
  println(s"getPet(2)              = $pet2")
  assert(pet2.id == 2)

  val busy = rpcError(petClient.listPets(limit = Some(500)))
  println(s"listPets(500)          = $busy   <- error declared in the spec")
  assert(busy == PetstoreErrors.PetsBusy)

  val notFound = rpcError(petClient.getPet(42))
  println(s"getPet(42)             = $notFound")
  assert(notFound.code == -32001)

  val badParams = rpcError(clientPeer.request("get_pet", Some(Json.Arr(Vector(Json.Str("x"))))))
  println(s"raw get_pet([\"x\"])     = $badParams")
  assert(badParams.code == -32602)

  val noMethod = rpcError(clientPeer.request("feed_pet", None))
  println(s"raw feed_pet           = $noMethod")
  assert(noMethod.code == -32601)

  Thread.sleep(100) // notifications are fire-and-forget
  println(s"server->client `log` notifications: ${logs.asScala.mkString("; ")}")
  assert(logs.size == 5)
  clientPeer.close()
  listener.close()

  /* ------------------------------------------------------------ 2 */
  section("2. simple-math-openrpc.json over in-memory pipes (by-position params)")
  import simplemath.client.SimpleMathClient
  import simplemath.server.SimpleMathServer

  val mathPeer = pipePeers(SimpleMathServer().handle)
  val math = SimpleMathClient(send = mathPeer.request)
  val sum = math.addition(Some(2), Some(2))
  val diff = math.subtraction(Some(4), Some(2))
  println(s"addition(2, 2) = $sum, subtraction(4, 2) = $diff")
  assert(sum == 4 && diff == 2)
  // paramStructure defaults to "either": a hand-written client may send by-name too
  val byName = mathPeer.request("addition", Some(Json.Obj(VectorMap("a" -> Json.Num("4"), "b" -> Json.Num("4")))))
  println(s"raw addition({a:4, b:4}) = ${byName.toJson()}")
  assert(byName == Json.Num("8"))

  /* ------------------------------------------------------------ 3 */
  section("3. params-by-name-petstore-openrpc.json (paramStructure by-name)")
  import petstorebyname.client.PetstoreByNameClient
  import petstorebyname.server.PetstoreByNameServer

  val byNamePeer = pipePeers(PetstoreByNameServer().handle)
  val byNameStore = PetstoreByNameClient(send = byNamePeer.request)
  println(s"listPets(limit = 1) = ${byNameStore.listPets(limit = Some(1))}")
  byNameStore.createPet()
  println("createPet()         = () (null result)")
  val positional = rpcError(byNamePeer.request("list_pets", Some(Json.Arr(Vector(Json.Num("1"))))))
  println(s"raw list_pets([1])  = $positional   <- by-name method rejects positional params")
  assert(positional.code == -32602)

  /* ------------------------------------------------------------ 4 */
  section("4. petstore-expanded-openrpc.json (allOf model, free-form result)")
  import petstoreexpanded.client.PetstoreExpandedClient
  import petstoreexpanded.models.NewPet
  import petstoreexpanded.server.PetstoreExpandedServer

  val expandedPeer = pipePeers(PetstoreExpandedServer().handle)
  val expanded = PetstoreExpandedClient(send = expandedPeer.request)
  val fluffy = expanded.createPet(Some(NewPet("fluffy", Some("cat"))))
  expanded.createPet(Some(NewPet("rex", Some("dog"))))
  val cats = expanded.getPets(tags = Some(Seq("cat")))
  val deleted = expanded.deletePetById(fluffy.id)
  println(s"createPet = $fluffy, getPets(tags = [cat]) = $cats, deletePetById = ${deleted.toJson()}")
  assert(cats == Seq(fluffy))

  println("\nALL OK")
}
