---
title: Limitations
description: Current OpenAPI4s boundaries and generated TODOs
---

# {{ page.title }}

- Payloads are **JSON only**.
- **JSON Schema input generates models only.** It can be one `.json` file, a directory of schemas, or a single HTTP(S) URL. Remote schemas are fetched **without authentication**, references are resolved against the document URL (**not `$id`**), and they can only reference other HTTP(S) schemas.
- **OpenRPC input** supports only local `$ref`s (`#/...`), and its servers and clients only with Tupson models. OpenRPC has no way to describe server-to-client methods, so those are not generated.
- **Regeneration is additive.** It never deletes Scala code, so you clean up after removals and renames in the contract yourself.
- http4s **path parameters are bound as `String`**. Parse them in the route body.
- http4s query parameters use typed DSL matchers. Types without a built-in decoder, such as UUIDs, dates and named enums, get one explicit **`given QueryParamDecoder[T] = ???`** for you to implement.
- **A missing required or malformed http4s query parameter doesn't match the route**, as usual with the http4s DSL. The request normally ends up as `404 Not Found`.
- **Non-repeated array query encodings** and **query parameter validation** are not implemented.
- The sttp backend doesn't generate **auth/security schemes, multipart bodies, streaming or non-JSON content types** yet.
