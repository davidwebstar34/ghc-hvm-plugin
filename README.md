# ghc-hvm-plugin

An experimental GHC plugin that lowers a small, explicit subset of GHC Core to HVM2 terms.

This repo is intentionally a compiler experiment, not a general-purpose backend. The value is in the approach: wiring a GHC Core plugin, inspecting the Core you actually get, evaluating a tiny monomorphic subset, and emitting runnable HVM2 for that subset.

## Building

```bash
cabal build
```

## Quick Demo

Requirements:

- GHC
- cabal-install
- `hvm` on your `PATH`

```bash
./scripts/smoke.sh
```

Expected result for both checked examples:

```text
Result: 42
```

The smoke check compiles [scratch/Main.hs](./scratch/Main.hs) and [scratch/Add.hs](./scratch/Add.hs), writes a local `generated.hvm` in the repo root, checks it against the committed reference outputs under `examples/`, and runs each through `hvm`. The generated file is ignored; the committed reference outputs live under `examples/`.

## What This Repo Shows

- Installing a custom GHC Core plugin
- Inspecting and filtering real Core bindings
- Evaluating a small closed `Int` subset before code generation
- Lowering a narrow top-level lambda subset to real HVM2 definitions
- Emitting parseable HVM2 terms
- Verifying the result with an end-to-end smoke script and CI

## Architecture

The current pipeline is documented in [docs/ARCHITECTURE.md](./docs/ARCHITECTURE.md).

## Handwritten HVM Files

- [test.hvm](./test.hvm) and [sum_rec.hvm](./sum_rec.hvm) are valid HVM2 references kept in the active repo surface.
- Older non-working experiments were moved to [legacy-hvm/](./legacy-hvm/).

## Scratch Programs

- [scratch/Constant.hs](./scratch/Constant.hs) is the minimal constant baseline.
- [scratch/Main.hs](./scratch/Main.hs) and [scratch/Add.hs](./scratch/Add.hs) are the current end-to-end examples used by the smoke script.

## Current Coverage

- Integer literals
- Closed `Int` arithmetic across current-module helper functions
- Top-level lambdas whose bodies are primitive `Int` arithmetic
- Top-level references
- Simple applications with type and coercion arguments erased
- Optional prelude injection via `-fplugin-opt=HvmPlugin:prelude=/absolute/path/to/prelude.hvm`

Unsupported Core forms currently fall back to `0`, and the plugin logs which bindings were degraded.

## Current Limits

- Typeclasses are only handled indirectly when a closed `Int` expression can be evaluated away
- Top-level lambda bodies still cannot call other generated functions directly
- Polymorphism, user ADTs, and general pattern matching are still out of scope

That means [scratch/Main.hs](./scratch/Main.hs) and [scratch/Add.hs](./scratch/Add.hs) now emit real HVM2 defs for `inc` and `add`, but the subset is still deliberately small.

## Goals

- Intercept GHC Core
- Output `.hvm` code that can be run via `hvm run-c` or compiled to CUDA with `hvm gen-cu`

## Status

- Early stage, but the repo now has two stable end-to-end demos, valid reference HVM2 examples, and a documented next step.

## License

[Apache-2.0](./LICENSE) or whichever you choose
