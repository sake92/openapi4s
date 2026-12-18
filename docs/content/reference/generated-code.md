---
title: Generated code
description: How OpenAPI schemas and operations map to Scala 3 code
---

# {{ page.title }}

## Schemas

Each named schema (an entry in `components.schemas`, a JSON Schema file, or a `$defs` entry) becomes a file in `models`.

| Schema | Scala |
|---|---|
| `object` with `properties` | `case class` |
| property not in `required` | Tupson: `Patch[T] = Patch.Keep`, left out of the JSON when unset; Circe: `Option[T]` |
| field order (Tupson) | fields without a default first; required `Option`, `Seq`, `Set` and `Map` fields default to `None` or empty, and a schema `default` is used when present |
| `nullable: true` (or `type: [T, "null"]`) property | `Option[T]`; with Tupson, `Patch[Option[T]]` if also not `required` |
| `string` enum | `enum` |
| `oneOf` of `$ref`s | a sealed type with one case per referenced model; `discriminator` and its `mapping` are used when present |
| `allOf` | one `case class` with the merged properties |
| `$ref` | the referenced model's type |
| `array` | `Seq[T]`, or `Set[T]` with `uniqueItems: true` |
| `object` with only `additionalProperties` | `Map[String, T]` |
| `object` with `properties` and `additionalProperties` | `case class` with an extra `@other additionalProperties: Map[String, Json]` field (Tupson only) |
| `string` | `String` (also for `password`, `email` and `byte` formats) |
| `string`, format `uuid` | `UUID` |
| `string`, format `date` | `LocalDate` |
| `string`, format `date-time` | `Instant` |
| `integer` | `Long` (`Int` with format `int32`) |
| `number` | `Double` (`Float` with format `float`) |
| `boolean` | `Boolean` |

Codecs are derived next to each model: `derives JsonRW` for Tupson, or a `given Codec` for Circe. Constraints become Validson validators for Tupson models with `--validation validson`, or Iron refined types with `--validation iron`.

### Unknown enum values

A server may add enum values or `oneOf` subtypes before your client is regenerated, and parsing a value the code doesn't know fails. With `--enumFallback` (Tupson only), each named string enum and discriminated `oneOf` gets a Tupson `@fallback` case that unknown values parse as:

```scala
enum Color derives JsonRW {
  case red, green
  @fallback case Unknown
}

@discriminator("type") sealed trait Shape derives JsonRW
case class Circle(radius: Int) extends Shape()
@fallback case class UnknownShape(`type`: String, @other rest: Map[String, Json]) extends Shape()
```

- `UnknownShape` keeps the discriminator value and the other fields, so it is written back unchanged.
- An enum's fallback case doesn't keep the value it read: `Color.Unknown` is written as `"Unknown"`. Don't send it back to the server.
- If the name is taken, by an enum value or another schema, a number is added: `Unknown2`, `UnknownShape2`.
- Inline enums are literal unions such as `"a" | "b"`, so they get no fallback.
- The flag is meant for clients. A server generated with it would accept unknown values instead of rejecting them. Sharaf query and path params still reject them.

The generator writes the fallback case, so regeneration keeps it. A fallback case you add by hand is lost on the next regeneration.

## Operations

Operations are grouped by their **first tag**. Untagged operations go to a `Default` group. Each group becomes one class:

| Backend | Class | One per operation |
|---|---|---|
| http4s | `routes/<Tag>Routes` with `def routes: HttpRoutes[IO]` | a `case` that returns `501 Not Implemented` |
| Sharaf | `controllers/<Tag>Controller` with `def routes: Routes` | a `case` that returns `501 Not Implemented` |
| sttp | `clients/<Tag>Client(baseUrl: String)` | a method named after `operationId` that returns an sttp `Request` |

Server cases decode the request body and query parameters for you. Replace the `501` response with your implementation.

## JSON-RPC methods

From an [OpenRPC](https://spec.open-rpc.org/) document, methods are grouped by their first tag like operations are:

| Backend | Class | One per method |
|---|---|---|
| Ekser server | `servers/<Tag>Server` with `def routes: RpcRoutes` | a `case "<method>"` that decodes the params into a local `case class Params` and throws `RpcError.notImplemented` |
| Ekser client | `clients/<Tag>Client(rpc: RpcClient)` | a blocking method named after the method, e.g. `tasks/list` becomes `tasksList` |

| OpenRPC | Scala |
|---|---|
| param with `required: true` | a plain field or argument |
| other params | server: the schema `default`, an empty collection or `Option[T] = None`; client: an empty collection or `Option[T] = None`, left out of the request when `None` |
| inline object or enum param | a named tuple or a literal union, as for Tupson inline bodies |
| `paramStructure: by-position` | the client sends an array in spec order; otherwise an object. The server accepts both |
| no `result` | a notification: the client uses `rpc.notify` and returns `Unit` |
| `result` with schema `type: null` | `Unit` |
| `errors`, `components.errors` | constants in `Errors`, e.g. `val petNotFound: RpcError = RpcError(-32001, "Pet not found")` |
| `servers` | constants in the client's `Servers` object |

`Params` fields are named exactly like the params, since they are matched by name on the wire. See [the Ekser how-to](/howtos/jsonrpc-ekser.html).

## Servers

With `--client sttp`, the document's top-level `servers` become constants in one shared object:

```scala
object Servers {
  val server1: String = "https://api.example.com"
  val server2: String = "https://staging.example.com"
}
```

Pass one of them, or any other URL, to a client's constructor: `PetsClient(Servers.server1)`.

## Placeholders to fill in

Besides route bodies, the generator emits `???` where it can't produce a working implementation. For example, http4s query parameters of types without a built-in decoder (UUIDs, dates, enums) get:

```scala
// TODO: implement query parameter decoding
given QueryParamDecoder[PetStatus] = ???
```

The [limitations](/reference/limitations.html) list the other cases.
