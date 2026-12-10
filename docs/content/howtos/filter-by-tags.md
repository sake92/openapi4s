---
layout: howto.html
title: Generate part of an API
description: Use operation tags to generate only the clients, routes and models you need
---

# {{ page.title }}

Large public APIs such as GitHub or Jira have hundreds of operations. Select the ones you need by their OpenAPI `tags`:

```shell
cs launch --scala-version 2.13.16 ba.sake::openapi4s-cli:0.10.0 \
  -M ba.sake.openapi4s.cli.OpenApi4sMain -- \
  --models circe \
  --client sttp \
  --url petstore.json \
  --basePackage com.example.petstore \
  --tags store
```

This generates only `StoreClient`. Tag names are matched case-insensitively.

## Exclude tags

`--excludeTags` removes tags from the selection. If a tag is in both lists, the exclusion wins:

```shell
  --excludeTags admin,internal
```

## Pick different tags for the server and the client

When you generate both, `--serverTags`/`--serverExcludeTags` and `--clientTags`/`--clientExcludeTags` override `--tags`/`--excludeTags` for that side only. For example, to serve the `pet` operations and call the `store` and `user` ones:

```shell
  --framework http4s --client sttp --serverTags pet --clientTags store,user
```

## Which models are generated

With a tag filter, OpenAPI4s generates only the models that the selected operations need. That includes every schema used by their parameters and request and response bodies, and everything those schemas reference, through properties, arrays, maps, `oneOf`/`anyOf`/`allOf` and discriminator mappings. When you generate both a server and a client, both selections count.

Models used by error responses are always generated, whatever you select. That covers `4xx`, `5xx` and `default` responses, and everything in `components.responses`.

The log reports how many models are kept:

```
INFO OpenApiWriter$ - Generating 2 of 8 models (reachable from selected tags + error responses). Use allModels to generate all.
```

To generate every model anyway, for example because your own code uses some of them, add `--allModels`.
