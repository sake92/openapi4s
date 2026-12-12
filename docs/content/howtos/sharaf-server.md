---
layout: howto.html
title: Generate a Sharaf server
description: Generate Sharaf controllers with Tupson models and Validson validation
---

# {{ page.title }}

[Sharaf](https://sake92.github.io/sharaf) servers use Tupson models, the default model backend. Add `--validation validson` so request bodies are validated against the contract's constraints:

```shell
cs launch --scala-version 2.13.16 ba.sake::openapi4s-cli:0.10.0 \
  -M ba.sake.openapi4s.cli.OpenApi4sMain -- \
  --framework sharaf \
  --validation validson \
  --url openapi.yaml \
  --basePackage com.example.pets
```

For the pets API from the [tutorials](/tutorials/http-client.html), this generates a `controllers` package with one controller per tag:

```scala
class PetsController {
  def routes = Routes {
    case GET -> Path("pets") =>
      case class QP(limit: Option[Int]) derives QueryStringRW
      val qp = Request.current.queryParamsValidated[QP]
      Response.withStatus(StatusCode.NotImplemented).withBody("TODO: return Seq[Pet]")
    case POST -> Path("pets") =>
      val reqBody = Request.current.bodyJsonValidated[NewPet]
      Response.withStatus(StatusCode.NotImplemented).withBody("TODO: return Pet")
    case GET -> Path("pets", param[Long](petId)) =>
      Response.withStatus(StatusCode.NotImplemented).withBody("TODO: return Pet")
  }
}
```

Path parameters are typed (`petId` is a `Long`), query parameters are decoded into a case class, and request bodies are parsed and validated. A query parameter's schema `default` becomes a default in `QP`, for example `limit: Int = 20`. Without `--validation validson`, the controllers use `queryParams` and `bodyJson` instead. Replace each `NotImplemented` response with your implementation:

```scala
    case GET -> Path("pets", param[Long](petId)) =>
      Option(pets.get(petId)) match
        case Some(pet) => Response.withBody(pet)
        case None      => Response.withStatus(StatusCode.NotFound).withBody(Error(s"Pet $petId not found"))
```

Start the server with `ExceptionMapper.json`, which turns parse and validation failures into JSON error responses:

```scala
//> using scala 3.9.0
//> using dep ba.sake::sharaf-potateh:0.25.0

import ba.sake.sharaf.*
import ba.sake.sharaf.potateh.PotatehSharafServer
import com.example.pets.controllers.PetsController

@main def main(): Unit =
  val routes = PetsController().routes
  PotatehSharafServer(routes, host = "localhost", port = 8181, exceptionMapper = ExceptionMapper.json).start()
```

Malformed JSON gets **`400 Bad Request`**. A body that breaks a constraint, such as an empty `name` when the contract says `minLength: 1`, gets **`422 Unprocessable Content`** with the details:

```json
{"status":422,"title":"Validation errors","detail":"","type":null,"instance":null,"invalidArguments":[{"path":"$.name","reason":"must be >= 1","value":""}]}
```

To serve several tags, combine the controllers' routes with `Routes.merge`.
