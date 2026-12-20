# Contributing to Fonia

Fonia is a sound engine written as pure functional F#: a sound is an immutable value, rendering is a pure function from
a patch, its controls and its state to a block of samples and the next state, and effects happen only where samples
leave for a device. A change is judged by that design first. A design that would look the same in C++, C# or Rust is
the wrong design here.

## Before you send a change

```bash
dotnet fsi build.fsx guard    # the conventions below, checked
dotnet fsi build.fsx all      # guard, build, and every test
```

Both must exit with 0. The guard is part of the build; do not bypass it. Expected values in a test come from an
oracle (a closed form, stored reference vectors, the scalar path, finite differences) or from values built by hand in
the test, never from the code under test. A test is never changed, skipped or loosened to make it pass; a deliberate
difference from an oracle is written down with its reason.

## Code conventions

- **British spelling** in identifiers, comments, documentation and messages (`Normaliser`, `Behaviour`, `Synthesiser`,
  `Colour`). Names that belong to others keep their spelling (`JsonSerializer`, `Initialize`).
- **Types are inferred; an annotation is the last resort.** Pipe the value in so a lambda knows its argument, use
  F#'s own functions (`String.length`, `Map.tryFind`), take a record instead of a bare .NET object, and leave a
  function generic when it does not need a concrete type. What remains (overloads nothing before the call can settle,
  byref-like types such as `Span<T>`) counts against the file's budget in `guard/annotations.baseline`; a budget may
  only go down.
- **Functional F#, designed, never translated.** Discriminated unions and records that make illegal states
  unrepresentable, with exhaustive matching; active patterns to name the cases of a parse; a type whose values must
  satisfy an invariant keeps its representation private and has one validating maker; `Result` and `Option` pipelines
  instead of checks; folds, `scan`, `unfold` and recursion with immutable accumulators instead of loops. No classes, no
  inheritance, no `null`, no exceptions for control flow. Interfaces are welcome as a named set of functions for an
  effect (a port, implemented by an object expression) and as a function shape for static dispatch.
- **Mutation** only in the files `src/mutation.allowed` lists, each with its reason: confined to one function, never
  shared, never part of a value that escapes, and the honest shape of the thing (a buffer filled in a kernel, the cell
  a device port needs). The default is none.
- **Effects only at the boundary**: no IO, clock, randomness or threads outside a device backend; noise comes from a
  seeded generator whose state is a value.
- **Errors are values.** A .NET call that can throw is wrapped once, and the handler matches the exception's type, one
  case for each type the call documents; never a catch-all.
- **No nested `if`/`then`/`else`**: pattern matching, and no wildcard on a domain union.
- **Modern F#**: `list[0]`, `task { }`, interpolated strings, `_.Member` shorthand.
- **Names reveal intent**, in the domain's words; no `Manager`, `Helper`, `Util`, `Misc` or `Common`.
- **No comments** in F# files. Code explains itself through names, types and small functions.
- **XML documentation** on every function and every type, in the Visual Studio form: `<summary>`, a `<param>` for each
  parameter, `<returns>` for each result other than `unit`, `<remarks>` only for a caveat, an invariant or a source;
  one `///` line on each record field; nothing on union cases or modules.
- **Tests are named as sentences** that state a behaviour, and the edges (empty, one element, first and last index,
  zero and the largest count) are fixed cases beside the generated ones. A vector path is compared with the scalar
  path bit for bit.

## Licence

By contributing you agree that your contribution is licensed under the Apache License, Version 2.0, as the rest of the
project is. Do not copy code, tests or coefficient tables from sources whose licence does not allow it; an algorithm
from a paper is implemented from the paper, and the paper is cited in the function's remarks.
