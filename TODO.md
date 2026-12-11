# TODO

- on release: update the CLI version in `docs/_data/project.yaml` and the fenced CLI examples in `docs/content/`
- mill-openapi4s plugin: expose `--client` / `--tags` flags (separate repo)

## Tupson features to adopt

- `@fallback` for unknown enum / sum type cases, so clients tolerate values added by the server.
- `dropNone` write option to leave out `None` fields instead of writing `null`.
