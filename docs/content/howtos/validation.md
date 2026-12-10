---
layout: howto.html
title: Validate requests
description: Enforce OpenAPI constraints such as minLength and minimum with Iron or Validson
---

# {{ page.title }}

Without a validation backend, models carry the contract's types but not its constraints (`minLength`, `maximum`, `pattern` and so on). Choose the backend that goes with your models:

| Models | Server | Validation |
|---|---|---|
| Circe | http4s | `--validation iron` |
| Tupson | Sharaf | `--validation validson` |

## Iron with http4s

Add `--validation iron` to the http4s command:

```shell
cs launch --scala-version 2.13.16 ba.sake::openapi4s-cli:0.10.0 \
  -M ba.sake.openapi4s.cli.OpenApi4sMain -- \
  --models circe \
  --framework http4s \
  --validation iron \
  --url openapi.yaml \
  --basePackage com.example.pets
```

Constrained properties get [Iron](https://iltotore.github.io/iron) refined types, generated into `models/Newtypes.scala`:

```scala
type Name = Name.T
object Name extends io.github.iltotore.iron.RefinedType[String, Not[Empty] & MinLength[1]]
```

```scala
case class NewPet(name: Name, tag: Option[String])
```

Add Iron to your dependencies:

```scala
//> using dep io.github.iltotore::iron:3.4.1
//> using dep io.github.iltotore::iron-circe:3.4.1
```

Iron constraints are checked while Circe decodes the request body, so an invalid `NewPet` is never created. Wrap your routes in http4s's `ErrorHandling` middleware to turn decoding failures into client errors, as in the [server tutorial](/tutorials/http-server.html):

```scala
import org.http4s.server.middleware.ErrorHandling

val routes = ErrorHandling.httpRoutes[IO](PetsRoutes(store).routes)
```

Invalid JSON gets **`400 Bad Request`**. Valid JSON that breaks an Iron constraint gets **`422 Unprocessable Entity`**:

```shell
curl -i -X POST localhost:8080/pets -H 'Content-Type: application/json' -d '{"name":""}'
# HTTP/1.1 422 Unprocessable Content
# The request body was invalid.
```

To build a refined value in your own code, use Iron's constructors, for example `Name("Rex")` for a literal or `Name.either(input)` for a runtime value.

## Validson with Sharaf

Tupson models come with a derived Validson `Validator`. With `--validation validson`, the generated Sharaf controllers decode request bodies with `bodyJsonValidated` and query parameters with `queryParamsValidated`, so constraint violations are rejected before your code runs. See [generate a Sharaf server](/howtos/sharaf-server.html).

You can also validate a value yourself:

```scala
import ba.sake.validson.*

NewPet(name = "", tag = None).validate
// List(ValidationError($.name,must be >= 1,))
```

## Not validated yet

Query parameter constraints are not validated yet. See the [limitations](/reference/limitations.html).
