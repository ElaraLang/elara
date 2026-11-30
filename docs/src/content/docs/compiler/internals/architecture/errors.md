---
title: Errors
---

The compiler has two main kinds of error: _reportable errors_ which are normal and expected, and reported to the user as such, and _internal errors_ which are unexpected and usually indicate a bug in the compiler.

## Reportable Errors

Reportable errors are instances of the `ElaraDiagnostic` class, defined in [`src/Elara/Error.hs`](https://github.com/ElaraLang/elara/blob/main/src/Elara/Error.hs). An instance describes an error as data: its severity, a unique code (see [`Elara.Error.Codes`](https://github.com/ElaraLang/elara/blob/main/src/Elara/Error/Codes.hs) for the list), a message, markers pointing into the source, and notes. The same data is rendered for both the terminal and the language server.

Each stage throws its own error type using an <code>Error</code> [effect](/compiler/internals/architecture/effects/) to handle the short circuiting. `runErrorAsElaraError` then rethrows it, with its original call stack, wrapped in the existential type `ElaraError`, so the error still causes the query to short circuit.

## Internal Errors

These aren't used much, mainly by some queries when they encounter an unexpected state. They're defined in [`Elara.Error.Internal`](https://github.com/ElaraLang/elara/blob/main/src/Elara/Error/Internal.hs), and implement `ElaraDiagnostic` like any other error. We don't really expect to have to catch or handle these in any special way, we just "let it crash"
