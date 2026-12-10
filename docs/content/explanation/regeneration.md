---
layout: explanation.html
title: How regeneration works
description: Why OpenAPI4s merges contract changes into editable sources instead of overwriting them
---

# {{ page.title }}

Most OpenAPI generators treat their output as disposable. They regenerate everything from scratch and ask you to put your code somewhere else, typically by implementing a generated interface. OpenAPI4s works differently: **generated files are your source files.** You edit them, commit them and review them like any other code, and you can still regenerate whenever the contract changes.

## Merging, not overwriting

On every run, OpenAPI4s generates the Scala code for the current contract, then **parses the existing file** (with [Regenesca](https://github.com/sake92/regenesca)) and merges the two:

- anything the contract needs but the file lacks, such as a model, a field, an enum case, a route case or a client method, is **added**, including inside existing classes;
- everything you wrote is **kept**: method bodies, extra constructor parameters, helper methods, imports and comments.

That is why a route you implemented survives regeneration, while a new operation shows up next to it as a fresh `501 Not Implemented` case. A new model field changes the case class signature, and the compiler then points to every place that constructs it.

## Only additions

Merging never deletes code. When the contract renames or removes something, OpenAPI4s adds the new definition and leaves the old one where it is, because it can't tell your code from leftover generated code. Removing stale code is your job, and the compiler helps you find what still uses it.

The same goes for changes inside an existing definition. If a field's type changes in the contract, check the generated diff and adjust the code if needed.

## Why this design

- **Reviewable changes.** The contract change and its Scala impact show up together in one diff.
- **No indirection.** Generated http4s code is plain http4s and generated Sharaf code is plain Sharaf. There's no wrapper interface to implement and no generated code hidden in `target/`.
- **Explicit gaps.** Unimplemented routes return `501`, and code the generator can't produce is `???`. Nothing is silently made up.

The [evolve the contract](/tutorials/evolve-api.html) tutorial goes through a regeneration step by step.
