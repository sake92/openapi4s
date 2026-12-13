# OpenRPC support: status

Last updated 2026-12-13.

## Goal

Generate Scala code from [OpenRPC](https://spec.open-rpc.org/) specs, which describe JSON-RPC 2.0 APIs, the same way
openapi4s does for OpenAPI. The first intended user is the deder tooling protocol.

## Where it stands

- **Working POC** in this folder. `./run.sh` generates code for the 4 official
  [open-rpc/examples](https://github.com/open-rpc/examples), checks that it compiles, and runs an end-to-end demo that
  ends with "ALL OK". See `README.md` for the layout.
- **Not integrated into openapi4s yet.** The POC generator is a standalone Scala 3 script that builds code from string
  templates.

## Why OpenRPC

It's the only standard made specifically for describing JSON-RPC APIs. Others were considered:

- **Smithy with JSON-RPC traits** (what BSP uses): a general modeling language with community traits, not a standard.
- **LSP metaModel:** LSP's own format, not meant for other APIs.
- **AsyncAPI:** maps awkwardly onto JSON-RPC.

There's no maintained OpenRPC parser for Java or Scala, so we parse it ourselves (see below).

The known gap: OpenRPC only describes client→server methods. Server→client notifications, which deder needs, require
an `x-` extension.

## Agreed design

- **Same split as OpenAPI:** models, client and server, each selectable. Models are plain tupson case classes with
  nothing JSON-RPC specific.
- **No traits, no runtime library, no `F[_]`.** Calls are blocking, errors are exceptions (`RpcException`), and there
  are no for-comprehensions. The spec keeps client and server in sync, so regenerate when the spec changes.
- **Server:** `XServer`, not "Controller", since JSON-RPC itself only uses the terms client and server. Sharaf-style:
  `handle(method, params): Json` with one `case XMethod.Foo =>` per method and a TODO body that the user fills in.
  regenesca merges cases by pattern.
- **Method enum:** `XMethod` with `wireName`. An unknown method is rejected with -32601 before the match, so the match
  covers exactly the methods in the spec.
- **Params read by name:** `p.required[Int]("petId")`. Params sent as an array are mapped to names through their order
  in the spec.
- **Client:** `XClient(send: (method, params) => Json)` with one blocking method per RPC method. Methods without a
  `result` are notifications and go through a second `notify` function.
- **Support file:** `JsonRpc.scala` doesn't depend on the spec (`RpcError`, `RpcException`, `RpcParams`,
  `RpcResult`). It's generated into the user's code base, and it's the only thing generated code needs besides tupson.
- **Not generated:** the connection (framing, `id` correlation, transports) is user code. `demo/Peer.scala` is an
  example of about 130 lines. A real JSON-RPC framework, like Sharaf is for HTTP, could later become a backend that
  generated code targets.
- **Parsing:** Jackson reads the OpenRPC document. Every schema, from components and inline ones from params and
  results, goes into a synthetic OpenAPI 3.1 document that swagger-parser resolves, so the existing schema pipeline
  (`SchemaDefinitionResolver`, model backends) can be reused. Verified with `$ref`, `allOf` and arrays.
- **Decided against:**
  - Treating params as required by default. OpenRPC's default is `required: false`, so params become `Option`. That
    matches the spec and how openapi4s handles OpenAPI.
  - Batch requests.
  - Adding `toJsonAst`/`fromJsonAst` to tupson. Values go through a string instead.
  - Dropping `null` for `None` fields. `Patch` covers the cases where a field must be missing instead.

## Open questions

- **Notifications extension:** the shape of the `x-` extension for server→client notifications, so deder's
  `Output`/`Log`/`Exit` can be generated.
- **Whether it's worth it for deder:** if only deder's own Scala server and CLI talk to each other, the shared Scala
  enums already keep them in sync. OpenRPC pays off once there are clients in other languages (IDE plugins, tools).

## Next steps (openapi4s integration)

1. **Parsing:** add an `OpenRpcDefinition` that uses Jackson plus the synthetic OpenAPI document described above.
2. **Models:** reuse the existing model backends (tupson, circe, validation) instead of the POC's type mapper.
3. **Generator:** a client/server generator in Scala 2.13 using scalameta quasiquotes and regenesca, producing
   `XMethod`, `XClient`, `XServer` and `JsonRpc.scala`. Test that regenesca merges server cases.
4. **CLI:** detect OpenRPC input from the top-level `"openrpc"` field.
5. **Tests and docs:** a compilation suite over the 4 official specs, plus a README section.
