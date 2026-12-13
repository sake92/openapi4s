# OpenRPC POC

Proof of concept for OpenRPC support in openapi4s. It isn't part of the build and isn't meant to be committed as is.
Run it with `./run.sh`, which needs `scala-cli`.

## Generated code, split like openapi4s splits OpenAPI

Choose parts with `models,client,server`. Example output for `petstore`:

| File | Part | What it is | Needs |
|---|---|---|---|
| `petstore/models/PetstoreModels.scala` | models | tupson case classes, nothing JSON-RPC | tupson |
| `petstore/client/PetstoreClient.scala` | client | `PetstoreClient(send)` with one blocking method per RPC method | protocol + support |
| `petstore/server/PetstoreServer.scala` | server | `PetstoreServer.handle(method, params): Json`, one `case` per method with a TODO body | protocol + support |
| `petstore/PetstoreMethod.scala` | client, server | method enum (`wireName`) plus `PetstoreErrors` from the spec | support |
| `jsonrpc/JsonRpc.scala` | client, server | support code that doesn't depend on the spec: `RpcError`, `RpcException`, `RpcParams`, `RpcResult` | tupson |

There's no runtime library and there are no traits to implement:

- **Server:** the user fills in the stub bodies, Sharaf-style. Unknown methods are rejected with -32601 before the
  exhaustive `match`. Bad params throw -32602.
- **Client:** takes `send: (method, params) => Json`.

## User code (`demo/`)

| File | What it is |
|---|---|
| `Peer.scala` | The connection: newline-delimited JSON, `id` correlation, many calls in flight, both directions. `peer.request` fits a client's `send`, `server.handle` fits a peer's `handle`. |
| `UnixSocket.scala` | A Unix domain socket using only the JDK |
| `servers/` | The generated server stubs with the TODOs filled in by hand |
| `Demo.scala` | End to end with the 4 official examples from [open-rpc/examples](https://github.com/open-rpc/examples) |

## Generator (`gen/OpenRpcGen.scala`)

Jackson reads the OpenRPC document. Every schema, from components and inline ones from params and results, goes into
a synthetic OpenAPI 3.1 document that swagger-parser resolves, so openapi4s can reuse its schema pipeline.
