---
title: CLI
description: OpenAPI4s command-line options
---

# {{ page.title }}

All runs generate models. Add `--framework` for a server or `--client` for a client.

```shell
cs launch --scala-version 2.13.16 ba.sake::openapi4s-cli:0.10.0 \
  -M ba.sake.openapi4s.cli.OpenApi4sMain -- \
  --models circe --framework http4s --client sttp \
  --url openapi.yaml --basePackage com.example.api
```

| Flag | Default | Description |
|---|---|---|
| `--models` | `tupson` | Model backend: `circe` or `tupson` |
| `--framework` | none | Server backend: `http4s` or `sharaf`; `ekser` for OpenRPC |
| `--validation` | `none` | Validation backend: `none`, `iron` or `validson` |
| `--client` | none | Client backend: `sttp`; `ekser` for OpenRPC |
| `--tags` | none | Comma-separated operation tags to include |
| `--excludeTags` | none | Comma-separated tags to exclude; wins over `--tags` |
| `--serverTags`, `--serverExcludeTags` | none | Server-only tag overrides |
| `--clientTags`, `--clientExcludeTags` | none | Client-only tag overrides |
| `--allModels` | off | Generate all models even when tag filters are set; see [generate part of an API](/howtos/filter-by-tags.html) |
| `--enumFallback` | off | Tupson only: add a `@fallback` case to named string enums and discriminated `oneOf`s, so values a newer server adds parse instead of failing; see [generated code](/reference/generated-code.html#unknown-enum-values) |
| `--url` | `openapi.json` | OpenAPI or OpenRPC URL/path, JSON Schema HTTP(S) URL, file, or directory |
| `--baseFolder` | `src/main/scala` | Generated source directory |
| `--basePackage` | required | Package for generated sources |
| `--logLevel` | `info` | `trace`, `debug`, `info`, `warn`, `error` or `off`; logs go to stderr |

## Generated layout

Sources are written below `<baseFolder>/<basePackage as a path>/`:

| Folder | Contents | When |
|---|---|---|
| `models` | One file per schema; `Newtypes.scala` with `--validation iron` | Always |
| `routes` | One `<Tag>Routes` class per tag | `--framework http4s` |
| `controllers` | One `<Tag>Controller` class per tag | `--framework sharaf` |
| `servers` | One `<Tag>Server` class per tag, plus `Errors.scala` when the document declares errors | `--framework ekser` |
| `clients` | One `<Tag>Client` class per tag, plus `Servers.scala` when the document has `servers` (and `Errors.scala` with Ekser) | `--client sttp` or `--client ekser` |

See [generated code](/reference/generated-code.html) for how schemas and operations map to Scala.

## Regeneration

Running the command again merges changes into the existing files instead of overwriting them. See [how regeneration works](/explanation/regeneration.html).

## Snapshots

Set `SNAPSHOT_VERSION` to the version reported by the main-branch CI job, then launch it from the Maven snapshots repository.

```shell
cs launch --scala-version 2.13.16 \
  -r https://central.sonatype.com/repository/maven-snapshots \
  "ba.sake::openapi4s-cli:${SNAPSHOT_VERSION}" \
  -M ba.sake.openapi4s.cli.OpenApi4sMain -- --help
```

Tagged releases are published to Maven Central.
