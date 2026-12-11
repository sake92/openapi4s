# TODO

## Tupson features to adopt

- `@fallback` for unknown enum / sum type cases, so clients tolerate values added by the server.
- `@other` for `additionalProperties` next to named properties (collect unknown keys into `Map[String, Json]`).
- `dropNone` write option to leave out `None` fields instead of writing `null`.
- `Patch[A]` (`Keep` / `Set`) for PATCH request bodies.
- `@aliases` for renamed fields or cases that should still read the old name.
- Bump the docs' tupson version to 0.35.1 once released: generated named tuples with `Option` fields rely on
  missing keys reading as `None` (see the TODO in `CompilationTestUtils`).
