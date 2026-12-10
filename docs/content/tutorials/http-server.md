---
layout: tutorial.html
title: Generate an HTTP server
description: Generate http4s routes from an OpenAPI document, implement them and call them with the generated client
---

# {{ page.title }}

In this tutorial you generate [http4s](https://http4s.org) routes for the pets API, implement them, and call the running server with the client from the [previous tutorial](/tutorials/http-client.html).
Work in the same folder as that tutorial. Its `openapi.yaml`, the `openapi4s` alias and the generated client are reused here.

## 1. Generate the routes

```shell
openapi4s --models circe --framework http4s --url openapi.yaml --basePackage com.example.pets
```

This adds a `routes` package with one class per tag. Generated code goes **into** your existing sources: the models are already up to date, so they don't change, and the client is left alone because this command doesn't generate one.

```scala
// src/main/scala/com/example/pets/routes/PetsRoutes.scala
package com.example.pets.routes
import java.time.*
import java.util.UUID
import cats.effect.IO
import org.http4s.{ HttpRoutes, QueryParamDecoder }
import org.http4s.dsl.io.*
import org.http4s.circe.CirceEntityCodec.*
import com.example.pets.models.*
class PetsRoutes {
  private object LimitQueryParamMatcher extends OptionalQueryParamDecoderMatcher[Int]("limit")
  def routes = HttpRoutes.of[IO] {
    case req @ GET -> Root / "pets" :? LimitQueryParamMatcher(limit) =>
      for {
        resp <- NotImplemented("TODO: return Seq[Pet]")
      } yield resp
    case req @ POST -> Root / "pets" =>
      for {
        reqBody <- req.as[NewPet]
        resp <- NotImplemented("TODO: return Pet")
      } yield resp
    case req @ GET -> Root / "pets" / petId =>
      for {
        resp <- NotImplemented("TODO: return Pet")
      } yield resp
  }
}
```

This is ordinary http4s code. Every operation has a route case: the query parameter matcher is in place, the request body is already decoded, and the placeholder response is **`501 Not Implemented`**, with a hint about what the route should return.

## 2. Implement the routes

Edit `PetsRoutes.scala` directly. Keep pets in memory with a `Ref`:

```scala
package com.example.pets.routes
import java.time.*
import java.util.UUID
import cats.effect.IO
import cats.effect.Ref
import org.http4s.{ HttpRoutes, QueryParamDecoder }
import org.http4s.dsl.io.*
import org.http4s.circe.CirceEntityCodec.*
import com.example.pets.models.*
class PetsRoutes(store: Ref[IO, Map[Long, Pet]]) {
  private object LimitQueryParamMatcher extends OptionalQueryParamDecoderMatcher[Int]("limit")
  def routes = HttpRoutes.of[IO] {
    case req @ GET -> Root / "pets" :? LimitQueryParamMatcher(limit) =>
      for {
        pets <- store.get.map(_.values.toSeq.sortBy(_.id))
        resp <- Ok(limit.fold(pets)(pets.take))
      } yield resp
    case req @ POST -> Root / "pets" =>
      for {
        reqBody <- req.as[NewPet]
        pet <- store.modify { pets =>
          val pet = Pet(id = pets.size + 1L, name = reqBody.name, status = PetStatus.available, tag = reqBody.tag)
          (pets + (pet.id -> pet), pet)
        }
        resp <- Created(pet)
      } yield resp
    case req @ GET -> Root / "pets" / petId =>
      for {
        pet <- store.get.map(pets => petId.toLongOption.flatMap(pets.get))
        resp <- pet.fold(NotFound(Error(s"Pet $petId not found")))(Ok(_))
      } yield resp
  }
}
```

The `petId` path segment is a `String`, so the code parses it with `toLongOption`. The `NotFound` body is the `Error` model from the contract.

## 3. Start the server

Replace `project.scala`. The server needs http4s on top of the client's dependencies:

```scala
//> using scala 3.9.0
//> using dep com.softwaremill.sttp.client4::core:4.1.0
//> using dep com.softwaremill.sttp.client4::circe:4.1.0
//> using dep io.circe::circe-generic:0.14.17
//> using dep org.http4s::http4s-ember-server:0.23.38
//> using dep org.http4s::http4s-dsl:0.23.38
//> using dep org.http4s::http4s-circe:0.23.38
```

Replace `Main.scala` with the server:

```scala
import cats.effect.{IO, IOApp, Ref}
import com.comcast.ip4s.*
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.middleware.ErrorHandling
import com.example.pets.models.Pet
import com.example.pets.routes.PetsRoutes

object Main extends IOApp.Simple:
  val run: IO[Unit] =
    Ref.of[IO, Map[Long, Pet]](Map.empty).flatMap { store =>
      val routes = ErrorHandling.httpRoutes[IO](PetsRoutes(store).routes)
      EmberServerBuilder
        .default[IO]
        .withHost(host"127.0.0.1")
        .withPort(port"8080")
        .withHttpApp(routes.orNotFound)
        .build
        .useForever
    }
```

`ErrorHandling` turns request bodies that can't be decoded into client errors: malformed JSON gets **`400 Bad Request`**, and JSON that doesn't match the model gets **`422 Unprocessable Entity`**.

Start the server:

```shell
scala-cli run . --main-class Main
```

In another terminal, try it with curl:

```shell
curl -X POST localhost:8080/pets -H 'Content-Type: application/json' -d '{"name":"Tom"}'
# {"id":1,"name":"Tom","status":"available","tag":null}

curl 'localhost:8080/pets?limit=10'
# [{"id":1,"name":"Tom","status":"available","tag":null}]

curl localhost:8080/pets/7
# {"message":"Pet 7 not found"}
```

## 4. Call it with the generated client

The client from the previous tutorial already targets `Servers.server1`, which is `http://localhost:8080`. Save this as `ClientDemo.scala`:

```scala
import sttp.client4.*
import com.example.pets.clients.*
import com.example.pets.models.*

@main def clientDemo(): Unit =
  val backend = DefaultSyncBackend()
  val client = PetsClient(Servers.server1)

  println(client.createPet(NewPet(name = "Rex", tag = Some("dog"))).send(backend).body)
  println(client.listPets(limit = None).send(backend).body)
  println(client.getPet(42).send(backend).body)
```

With the server still running:

```shell
scala-cli run . --main-class clientDemo
```

```
Right(Pet(2,Rex,available,Some(dog)))
Right(List(Pet(1,Tom,available,None), Pet(2,Rex,available,Some(dog))))
Left(sttp.client4.ResponseException$UnexpectedStatusCode: statusCode: 404, response: {"message":"Pet 42 not found"})
```

The client and the server are generated from one contract and share the same model classes, so they agree on every path, parameter and JSON field.

## Going further

- **Sharaf instead of http4s:** see [generate a Sharaf server](/howtos/sharaf-server.html).
- **Constraint validation:** the contract says `name` has `minLength: 1`, but the server still accepts `""`. See [validate requests](/howtos/validation.html).

Next: [evolve the contract](/tutorials/evolve-api.html) without losing this implementation.
