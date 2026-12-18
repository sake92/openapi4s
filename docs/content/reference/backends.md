---
title: Backends and dependencies
description: Compatible model, server, validation and client backends
---

# {{ page.title }}

Choose one model backend, an optional server backend, an optional validation backend and an optional client backend. OpenAPI documents use the HTTP backends; OpenRPC documents use Ekser.

| Purpose | Backend | Compatibility |
|---|---|---|
| Models | `circe` | http4s, sttp and Iron |
| Models | `tupson` | Sharaf, sttp, Ekser and Validson |
| Server | `http4s` | Use with Circe models |
| Server | `sharaf` | Use with Tupson models |
| Server | `ekser` | OpenRPC input, with Tupson models |
| Validation | `iron` | Use with Circe models |
| Validation | `validson` | Use with Tupson models |
| Client | `sttp` | Use with Circe or Tupson models |
| Client | `ekser` | OpenRPC input, with Tupson models |

Generated-code compilation is tested on Scala 3.9.0.

| Generated code | Dependencies |
|---|---|
| Tupson models | `ba.sake::tupson:0.37.0` |
| Circe models | `io.circe::circe-core:0.14.17`, `io.circe::circe-generic:0.14.17` |
| Sharaf controllers | `ba.sake::sharaf-potateh:0.25.0` |
| http4s routes | `org.http4s::http4s-dsl:0.23.38`, `org.http4s::http4s-circe:0.23.38`, plus a server such as `http4s-ember-server` |
| Ekser servers and clients | `ba.sake::ekser-core:0.1.0-SNAPSHOT`, from `https://central.sonatype.com/repository/maven-snapshots/` |
| Validson validation | `ba.sake::validson:0.20.0` |
| Iron validation | `io.github.iltotore::iron:3.4.1`, `iron-circe:3.4.1` |
| sttp clients | `com.softwaremill.sttp.client4::core:4.1.0`, plus `com.softwaremill.sttp.client4::circe:4.1.0` (Circe) or `ba.sake::tupson-sttp:0.37.0` (Tupson) |

The [sbt](https://github.com/sake92/sbt-openapi4s), [Mill](https://github.com/sake92/mill-openapi4s) and [Deder](https://github.com/sake92/deder-plugins/tree/main/deder-openapi4s) plugins have equivalent build settings.
