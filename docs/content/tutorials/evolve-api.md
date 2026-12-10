---
layout: tutorial.html
title: Evolve the contract
description: Change the OpenAPI document, regenerate, and keep your handwritten implementation
---

# {{ page.title }}

APIs change. In this tutorial you add a field and an endpoint to the pets contract, regenerate, and let the compiler show you what to update. The route implementations from the [server tutorial](/tutorials/http-server.html) are kept.

Work in the same folder as the server tutorial.

## 1. Change the contract

In `openapi.yaml`, add a `birthDate` property to **both** `Pet` and `NewPet`:

```yaml
        tag:
          type: string
        birthDate:
          type: string
          format: date
```

Then add a `delete` operation under `/pets/{petId}`, next to `get`:

```yaml
    delete:
      tags: [pets]
      operationId: deletePet
      parameters:
        - name: petId
          in: path
          required: true
          schema:
            type: integer
            format: int64
      responses:
        "204":
          description: Deleted
        "404":
          description: Not found
```

## 2. Regenerate

Run the same command as before:

```shell
openapi4s --models circe --framework http4s --url openapi.yaml --basePackage com.example.pets
```

Look at the changes, for example with `git diff`. Each change is a small addition:

```diff
-case class Pet(id: Long, name: String, status: PetStatus, tag: Option[String])
+case class Pet(id: Long, name: String, status: PetStatus, tag: Option[String], birthDate: Option[LocalDate])
```

```diff
-case class NewPet(name: String, tag: Option[String])
+case class NewPet(name: String, tag: Option[String], birthDate: Option[LocalDate])
```

```diff
         resp <- pet.fold(NotFound(Error(s"Pet $petId not found")))(Ok(_))
       } yield resp
+    case req @ DELETE -> Root / "pets" / petId =>
+          for {
+            resp <- NotImplemented()
+          } yield resp
   }
```

Your edits are still there: the `store` constructor parameter, the `Ref` import and the three route bodies.
OpenAPI4s parses the existing Scala file and merges the new definitions into it. It does not overwrite the file.

## 3. Let the compiler guide you

```shell
scala-cli compile .
```

```
[error] ./src/main/scala/com/example/pets/routes/PetsRoutes.scala:22:21
[error] missing argument for parameter birthDate of method apply in object Pet ...
[error] ./ClientDemo.scala:9:28
[error] missing argument for parameter birthDate of method apply in object NewPet ...
```

These are the places where the new field matters. In `PetsRoutes.scala`, pass the field through:

```scala
val pet = Pet(id = pets.size + 1L, name = reqBody.name, status = PetStatus.available, tag = reqBody.tag, birthDate = reqBody.birthDate)
```

In `ClientDemo.scala`, add `birthDate = None` to the `NewPet(...)` call.

## 4. Implement the new endpoint

Unlike a missing field, a new endpoint doesn't break compilation. It returns `501 Not Implemented` until you replace the placeholder:

```scala
    case req @ DELETE -> Root / "pets" / petId =>
      for {
        deleted <- store.modify { pets =>
          val id = petId.toLongOption
          (pets -- id, id.exists(pets.contains))
        }
        resp <- if deleted then NoContent() else NotFound(Error(s"Pet $petId not found"))
      } yield resp
```

Restart the server and try it:

```shell
curl -X POST localhost:8080/pets -H 'Content-Type: application/json' -d '{"name":"Tom","birthDate":"2020-05-17"}'
# {"id":1,"name":"Tom","status":"available","tag":null,"birthDate":"2020-05-17"}

curl -i -X DELETE localhost:8080/pets/1
# HTTP/1.1 204 No Content
```

To get a `deletePet` method on the client too, add `--client sttp` to the generation command.

## What regeneration does not do

Merging is **additive**. If you rename or remove something in the contract, OpenAPI4s adds the new definition but doesn't delete the old one. Remove obsolete code yourself, using the compiler to find what still refers to it.

Commit the generated sources together with the contract change. A reviewer then sees the contract change and its effect on the Scala code in one diff.

See [how regeneration works](/explanation/regeneration.html) for the details.
