---
title: Effects
---

The compiler uses the [Effectful](https://hackage.haskell.org/package/effectful) library to manage side effects in a structured, composable way.

## Overview

- All compiler operations are expressed as `Eff es a` computations with explicit effect constraints
- The full effect stack is assembled in `Elara.withCompilerEnv` and `app/Main.hs`
- Effects use membership constraints (e.g. `FileSystem :> es`) rather than concrete stacks, so functions only declare the effects they need
- Reusable type aliases like `ConsQueryEffects` and `QueryEffects` bundle common effect sets

:::note
While technically orthogonal, the effect system is closely tied to the [query engine](/compiler/internals/architecture/queries/), with each query having access to a specific set of effects.
:::

## Effect Stack

Every query runs with the effects in `QueryEffects`, defined in [`src/Elara/Query/Effects.hs`](https://github.com/ElaraLang/elara/blob/main/src/Elara/Query/Effects.hs):

- `SourceFiles` - reads source files, which may come from an in-memory overlay (such as unsaved editor buffers) instead of disk
- `Error ElaraError` - the ability to raise reportable errors
- `Writer [ElaraWarning]` - the ability to report warnings
- `UniqueGen` - the ability to generate fresh unique numbers
- `StructuredDebug` - for debug logging

Queries that fetch other queries also need `Rock`. Others may require additional effects, which they can add to their constraints as needed.

## Individual Effects

### Error

This is just the standard `Effectful.Error.Static` effect, but we use an existential wrapper `ElaraError` to allow any type of error that implements the `ElaraDiagnostic` class. See [Errors](/compiler/internals/architecture/errors/).

### Warnings

Warnings don't short circuit, so they are collected with the standard writer effect. `reportElaraWarning` accepts anything that implements `ElaraDiagnostic`.

### UniqueGen

Defined in [`src/Elara/Data/Unique/Effect.hs`](https://github.com/ElaraLang/elara/blob/main/src/Elara/Data/Unique/Effect.hs). It provides a simple interface for generating fresh unique numbers, which can be used as unique identifiers.

It has a few interpretations:
- `uniqueGenToGlobalIO` - a global counter in IO, used in the main compiler environment
- `uniqueGenToState` - reinterpret as a pure state effect

### StructuredDebug

Defined in [`src/Elara/Logging.hs`](https://github.com/ElaraLang/elara/blob/main/src/Elara/Logging.hs)

Provides a structured logging interface for logging messages of all levels (not just debug), with namespaces and hierarchical contexts. 

Interpretations:
- `structuredDebugToLogWith` - logs to the `Log` effect
- `ignoreStructuredDebug` - discards all output

### Rock (Query)

Defined in [`src/Rock/Memo.hs`](https://github.com/ElaraLang/elara/blob/main/src/Rock/Memo.hs)

This is an improved version of the [Rock](https://hackage.haskell.org/package/rock) query library,
ported to use `Effectful` by [`expipiplus1`](https://github.com/ollef/rock/issues/12#issuecomment-2336637410) on GitHub.

Our additions include improving the memoisation to make it more behind the scenes rather than needing `IOE` in every query, and adding the ability to trace query dependencies for debugging and visualisation.

See the [Queries Documentation](/compiler/internals/architecture/queries/) for more details on how we use this in the compiler.
