---
layout: howto.html
title: Generate a JSON-RPC server and client from OpenRPC
description: Generate Ekser JSON-RPC servers and clients with Tupson models from an OpenRPC document
---

# {{ page.title }}

[OpenRPC](https://spec.open-rpc.org/) describes JSON-RPC 2.0 APIs the way OpenAPI describes HTTP APIs. From an OpenRPC document, OpenAPI4s generates Tupson models, plus servers and clients for [Ekser](https://github.com/sake92/ekser), a JSON-RPC framework in the style of Sharaf. The input is detected by the document's top-level `openrpc` field:

```shell
cs launch --scala-version 2.13.16 ba.sake::openapi4s-cli:0.10.0 \
  -M ba.sake.openapi4s.cli.OpenApi4sMain -- \
  --framework ekser \
  --client ekser \
  --url petstore-openrpc.json \
  --basePackage com.example.pets
```

The generated code looks like the [Sharaf](/howtos/sharaf-server.html) and [sttp](/tutorials/http-client.html) code. Methods are grouped by their first tag, `models` holds the schemas, and regeneration merges into your edits.

## Servers

`servers/<Tag>Server` has one `case` per method. The method's params are decoded into a local `case class Params`, like Sharaf's `QP`. Params sent by name and by position both work, because the fields keep the spec's order:

```scala
class PetsServer {
  def routes = RpcRoutes {
    case "list_pets" =>
      case class Params(limit: Option[Int] = None) derives JsonRW
      val params = RpcContext.current.paramsAs[Params]
      throw RpcException(RpcError.notImplemented("TODO: return Seq[Pet]"))
    case "get_pet" =>
      case class Params(petId: Int) derives JsonRW
      val params = RpcContext.current.paramsAs[Params]
      throw RpcException(RpcError.notImplemented("TODO: return Pet"))
  }
}
```

Replace each `notImplemented` with your implementation. Return the result with `RpcResult(value)`, and throw `RpcException` to answer with an error:

```scala
    case "get_pet" =>
      case class Params(petId: Int) derives JsonRW
      val params = RpcContext.current.paramsAs[Params]
      Option(pets.get(params.petId)) match
        case Some(pet) => RpcResult(pet)
        case None      => throw RpcException(Errors.petNotFound)
```

Missing, unknown or mistyped params get `-32602 Invalid params` before your code runs. A param that may be left out gets its schema `default`, an empty collection or `None`. A method without a `result` is a notification; return `Json.Null` from it. The errors the spec declares become constants in `Errors`.

Serve the routes on any Ekser transport. To serve several tags, merge their routes:

```scala
import java.nio.file.Path
import ba.sake.ekser.*
import com.example.pets.servers.{PetsServer, StoreServer}

@main def server(): Unit = {
  val handler = RpcHandler(RpcRoutes.merge(Seq(PetsServer().routes, StoreServer().routes)))
  UnixSocket.serve(Path.of("/tmp/pets.sock"))(conn => Peer(conn, handler))
}
```

## Clients

`clients/<Tag>Client` has one blocking method per JSON-RPC method. It calls through any Ekser `RpcClient`: a `Peer` on a Unix socket, TCP or stdio, or an `SttpRpcClient` over HTTP.

```scala
import java.nio.file.Path
import ba.sake.ekser.*
import com.example.pets.clients.PetsClient

@main def client(): Unit = {
  val peer = Peer(UnixSocket.connect(Path.of("/tmp/pets.sock")))
  try {
    val pets = PetsClient(peer)
    println(pets.getPet(1))
    println(pets.listPets(limit = Some(10)))
  } finally peer.close()
}
```

A param that may be left out is `None` by default, and is then left out of the request. Params are sent by name, unless the method's `paramStructure` is `by-position`. An error response throws `RpcException`, with the error's code, message and data in `e.error`. A notification method sends with `rpc.notify` and returns as soon as the notification is sent.

## Dependencies

```scala
//> using repository https://central.sonatype.com/repository/maven-snapshots/
//> using dep ba.sake::ekser-core:0.1.0-SNAPSHOT
//> using dep ba.sake::tupson:0.36.0
```

Ekser isn't released yet, so it comes from the snapshot repository.
