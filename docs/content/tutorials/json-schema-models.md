---
layout: tutorial.html
title: Generate models from JSON Schema
description: Turn JSON Schema files into Scala 3 case classes with JSON codecs and validators
---

# {{ page.title }}

In this tutorial you turn two JSON Schema files into Scala 3 case classes, then use them to parse, write and validate JSON.
You need [Coursier](https://get-coursier.io) (`cs`) and [Scala CLI](https://scala-cli.virtuslab.org).

## 1. Set up the generator

Define a shell alias for the OpenAPI4s CLI. The later tutorials use it too:

```shell
alias openapi4s='cs launch --scala-version 2.13.16 ba.sake::openapi4s-cli:0.10.0 -M ba.sake.openapi4s.cli.OpenApi4sMain --'
```

## 2. Write the schemas

Create an empty project folder with a `schemas` folder inside it. Save this as `schemas/person.json`:

```json
{
  "$schema": "https://json-schema.org/draft/2020-12/schema",
  "title": "Person",
  "type": "object",
  "required": ["name", "address"],
  "properties": {
    "name": { "type": "string", "minLength": 1 },
    "age": { "type": "integer", "minimum": 0 },
    "email": { "type": "string", "format": "email" },
    "address": { "$ref": "address.json" }
  }
}
```

and this as `schemas/address.json`:

```json
{
  "title": "Address",
  "type": "object",
  "required": ["street", "city"],
  "properties": {
    "street": { "type": "string" },
    "city": { "type": "string" }
  }
}
```

`Person` references `Address` with a relative `$ref`.

## 3. Generate the models

```shell
openapi4s --url schemas --basePackage com.example --validation validson
```

With `--url` set to a folder, OpenAPI4s reads every `.json` file in it, including subfolders. Models use the default backend, [Tupson](https://github.com/sake92/tupson), and are written to `src/main/scala/com/example/models`:

```scala
// src/main/scala/com/example/models/Person.scala
package com.example.models
import ba.sake.tupson.*
import ba.sake.validson.Validator
case class Person(name: String, address: Address, age: Patch[Long] = Patch.Keep, email: Patch[String] = Patch.Keep) derives JsonRW
object Person { given Validator[Person] = Validator.derived[Person].minLength(_.name, 1) }
```

Notice how the schema maps to Scala:

- each schema's `title` becomes the class name;
- properties that are not `required` become [`Patch`](https://sake92.github.io/tupson/howtos/patch-requests.html) fields: `Patch.Keep` leaves the key out, `Patch.Set(value)` writes it;
- fields with a default come last, so you only pass the required ones: `Person(name = "Ada", address = ...)`;
- the `$ref` becomes the `Address` type;
- with `--validation validson`, `minLength` becomes a [Validson](https://github.com/sake92/validson) rule. Without it, no validators are generated.

## 4. Use the models

Save this as `project.scala`:

```scala
//> using scala 3.9.0
//> using dep ba.sake::tupson:0.36.0
//> using dep ba.sake::validson:0.20.0
```

and this as `Main.scala`:

```scala
import ba.sake.tupson.*
import ba.sake.validson.*
import com.example.models.*

@main def run(): Unit =
  val json = """{ "name": "Ada", "age": 36, "address": { "street": "Main St 1", "city": "London" } }"""

  val person = json.parseJson[Person]
  println(person)

  println(person.copy(age = Patch.Set(37)).toJson())

  val invalid = person.copy(name = "")
  println(invalid.validate)
```

Run it:

```shell
scala-cli run .
```

```
Person(Ada,Address(Main St 1,London),Set(36),Keep)
{"name":"Ada","address":{"street":"Main St 1","city":"London"},"age":37}
List(ValidationError($.name,must be >= 1,))
```

## 5. Change a schema

Add a `phone` property to `person.json`, then run the generation command again. `Person` gets a new `phone: Patch[String] = Patch.Keep` field.
OpenAPI4s merges changes into the existing files instead of overwriting them, so code you add to a generated file stays there.

## Going further

- **Circe instead of Tupson:** add `--models circe`. You then need `io.circe::circe-generic:0.14.17` in place of Tupson.
- **Naming:** give every top-level schema a unique `title`. Without a `title`, the file name becomes the model name. Schemas under `$defs` become models of their own.
- **Remote schemas:** `--url` also accepts one HTTP(S) URL. See the [limitations](/reference/limitations.html) for how references are resolved.
- JSON Schema input produces **models only**. For clients and servers you need an OpenAPI document, which is the subject of the next tutorial.

Next: [generate an HTTP client](/tutorials/http-client.html).
