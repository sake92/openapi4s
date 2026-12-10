---
title: CLI
description: OpenAPI4s command-line options
---

# {{ page.title }}

All runs generate models. Add `--framework` for a server or `--client` for a client.

| Flag | Default | Description |
|---|---|---|
| `--models` | `tupson` | Model backend: `circe` or `tupson` |
| `--framework` | none | Server backend: `http4s` or `sharaf` |
| `--validation` | `none` | Validation backend: `none`, `iron` or `validson` |
| `--client` | none | Client backend: `sttp` |
| `--tags` | none | Comma-separated operation tags to include |
| `--excludeTags` | none | Comma-separated tags to exclude; wins over `--tags` |
| `--serverTags`, `--serverExcludeTags` | none | Server-only tag overrides |
| `--clientTags`, `--clientExcludeTags` | none | Client-only tag overrides |
| `--allModels` | off | Generate all models even when tag filters are set |
| `--url` | `openapi.json` | OpenAPI URL/path, JSON Schema HTTP(S) URL, file, or directory |
| `--baseFolder` | `src/main/scala` | Generated source directory |
| `--basePackage` | required | Package for generated sources |

## Minimal models

When tag filters are set, only the models the selected operations need are generated.
That means every schema the operations reference (path, query and header params,
request and response bodies) plus everything those schemas reference, followed through
properties, arrays, maps, `oneOf`/`anyOf`/`allOf` and discriminator mappings.
When generating both a server and a client, the models for both selections are combined.

Models used by error responses (`4xx`, `5xx`, `default`, and all `components.responses`)
are always generated, whichever operations are selected.

Pass `--allModels` to generate every model, as when no tag filter is set:

```shell
cs launch --scala-version 2.13.16 ba.sake::openapi4s-cli:0.10.0 \
  -M ba.sake.openapi4s.cli.OpenApi4sMain -- \
  --client sttp \
  --url openapi.json \
  --basePackage com.example.api \
  --tags pet \
  --allModels
```

Generated sources land below `<baseFolder>/<basePackage path>/` in `models`, `controllers`, `routes` and `clients`, depending on the selected backends.

## Snapshots

Set `SNAPSHOT_VERSION` to the version reported by the main-branch CI job, then launch it from the Maven snapshots repository.

```shell
cs launch --scala-version 2.13.16 \
  -r https://central.sonatype.com/repository/maven-snapshots \
  "ba.sake::openapi4s-cli:${SNAPSHOT_VERSION}" \
  -M ba.sake.openapi4s.cli.OpenApi4sMain -- --help
```

Tagged releases are published to Maven Central.
