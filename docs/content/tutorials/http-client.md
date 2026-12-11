---
layout: tutorial.html
title: Generate an HTTP client
description: Generate a typed sttp client from an OpenAPI document and call it
---

# {{ page.title }}

In this tutorial you write a small OpenAPI document for a pets API, generate Circe models and an [sttp](https://sttp.softwaremill.com) client from it, and call the client. The next tutorial implements the server for the same API.

If you haven't done the [JSON Schema tutorial](/tutorials/json-schema-models.html), define the CLI alias first:

```shell
alias openapi4s='cs launch --scala-version 2.13.16 ba.sake::openapi4s-cli:0.10.0 -M ba.sake.openapi4s.cli.OpenApi4sMain --'
```

## 1. Write the contract

In an empty folder, save this as `openapi.yaml`:

```yaml
openapi: 3.1.0
info:
  title: Pets API
  version: 1.0.0
servers:
  - url: http://localhost:8080
paths:
  /pets:
    get:
      tags: [pets]
      operationId: listPets
      parameters:
        - name: limit
          in: query
          required: false
          schema:
            type: integer
            format: int32
      responses:
        "200":
          description: All pets
          content:
            application/json:
              schema:
                type: array
                items:
                  $ref: "#/components/schemas/Pet"
    post:
      tags: [pets]
      operationId: createPet
      requestBody:
        required: true
        content:
          application/json:
            schema:
              $ref: "#/components/schemas/NewPet"
      responses:
        "201":
          description: Created pet
          content:
            application/json:
              schema:
                $ref: "#/components/schemas/Pet"
  /pets/{petId}:
    get:
      tags: [pets]
      operationId: getPet
      parameters:
        - name: petId
          in: path
          required: true
          schema:
            type: integer
            format: int64
      responses:
        "200":
          description: A pet
          content:
            application/json:
              schema:
                $ref: "#/components/schemas/Pet"
        "404":
          description: Not found
          content:
            application/json:
              schema:
                $ref: "#/components/schemas/Error"
components:
  schemas:
    Pet:
      type: object
      required: [id, name, status]
      properties:
        id:
          type: integer
          format: int64
        name:
          type: string
          minLength: 1
        status:
          $ref: "#/components/schemas/PetStatus"
        tag:
          type: string
    NewPet:
      type: object
      required: [name]
      properties:
        name:
          type: string
          minLength: 1
        tag:
          type: string
    PetStatus:
      type: string
      enum: [available, pending, sold]
    Error:
      type: object
      required: [message]
      properties:
        message:
          type: string
```

## 2. Generate the client

```shell
openapi4s --models circe --client sttp --url openapi.yaml --basePackage com.example.pets
```

This writes two packages below `src/main/scala/com/example/pets`:

- `models`: `Pet`, `NewPet`, `PetStatus` (a Scala `enum`) and `Error`, each with a Circe `Codec`;
- `clients`: one client class per tag, here `PetsClient`, plus a `Servers` object.

```scala
// src/main/scala/com/example/pets/clients/PetsClient.scala
package com.example.pets.clients
import sttp.client4.*
import sttp.client4.circe.*
import com.example.pets.models.*
class PetsClient(baseUrl: String) {
  def listPets(limit: Option[Int]): Request[Either[ResponseException[String], Seq[Pet]]] = {
    basicRequest.get(uri"$baseUrl/pets?limit=$limit").response(asJson[Seq[Pet]])
  }
  def createPet(newPet: NewPet): Request[Either[ResponseException[String], Pet]] = {
    basicRequest.post(uri"$baseUrl/pets").body(asJson(newPet)).response(asJson[Pet])
  }
  def getPet(petId: Long): Request[Either[ResponseException[String], Pet]] = {
    basicRequest.get(uri"$baseUrl/pets/$petId").response(asJson[Pet])
  }
}
```

```scala
// src/main/scala/com/example/pets/clients/Servers.scala
package com.example.pets.clients
object Servers { val server1: String = "http://localhost:8080" }
```

Each operation becomes a method that **builds** an sttp `Request` without sending it. You choose the backend (synchronous, `Future`, cats-effect, ZIO...) and add headers, timeouts or retries before sending.
`Servers` holds the document's `servers` URLs as `server1`, `server2`, ... Every client takes its base URL as a constructor argument, so you can also pass any other URL.

## 3. Call the API

You don't have a server yet, so use sttp's stub backend, which answers requests with canned responses. The same setup works in unit tests.

Save this as `project.scala`:

```scala
//> using scala 3.9.0
//> using dep com.softwaremill.sttp.client4::core:4.1.0
//> using dep com.softwaremill.sttp.client4::circe:4.1.0
//> using dep io.circe::circe-generic:0.14.17
```

and this as `Main.scala`:

```scala
import sttp.client4.*
import sttp.client4.testing.*
import com.example.pets.clients.*
import com.example.pets.models.*

@main def run(): Unit =
  val backend = SyncBackendStub
    .whenRequestMatches(_.uri.path == List("pets", "1"))
    .thenRespondAdjust("""{ "id": 1, "name": "Rex", "status": "available" }""")
    .whenRequestMatches(_.method.method == "POST")
    .thenRespondAdjust("""{ "id": 2, "name": "Tom", "status": "pending" }""")
    .whenAnyRequest
    .thenRespondNotFound()

  val client = PetsClient(Servers.server1)

  val pet: Either[ResponseException[String], Pet] = client.getPet(1).send(backend).body
  println(pet)

  val created = client.createPet(NewPet(name = "Tom", tag = None)).send(backend).body
  println(created)

  client.getPet(99).send(backend).body match
    case Right(pet) => println(s"Found $pet")
    case Left(ResponseException.UnexpectedStatusCode(body, meta)) => println(s"HTTP ${meta.code}: $body")
    case Left(ResponseException.DeserializationException(body, error, _)) => println(s"Bad JSON: $error")
```

```shell
scala-cli run .
```

```
Right(Pet(1,Rex,available,None))
Right(Pet(2,Tom,pending,None))
HTTP 404: Not Found
```

A response body that doesn't match the schema is a `DeserializationException`. A non-2xx status is an `UnexpectedStatusCode`, which carries the raw error body.

## Going further

- **Tupson instead of Circe:** use `--models tupson` with the dependencies `ba.sake::tupson:0.36.0`, `ba.sake::tupson-sttp:0.36.0` and `ba.sake::validson:0.20.0`.
- **Large APIs:** generate a client for only the tags you use. See [generate part of an API](/howtos/filter-by-tags.html).
- Some features are not generated yet, such as auth schemes and multipart bodies. See the [limitations](/reference/limitations.html).

Next: [generate an HTTP server](/tutorials/http-server.html) for the same contract.
