# ghc-hvm-plugin

An experimental GHC plugin that lowers a small subset of GHC Core to HVM2 terms.

## Building

```bash
cabal build
```

## Smoke Check

```bash
cabal exec ghc -- -package ghc -fplugin=HvmPlugin -c -i./scratch scratch/Smoke.hs
hvm run generated.hvm
```

Expected result:

```text
Result: 42
```

The plugin writes `generated.hvm` in the current working directory.

## Current Coverage

- Integer literals
- Top-level references
- Simple applications with type and coercion arguments erased
- Optional prelude injection via `-fplugin-opt=HvmPlugin:prelude=/absolute/path/to/prelude.hvm`

Unsupported Core forms currently fall back to `0`, and the plugin logs which bindings were degraded.

## Goals

- Intercept GHC Core
- Output `.hvm` code that can be run via `hvm run-c` or compiled to CUDA with `hvm gen-cu`

## Status

- Early stage, but the basic build and smoke path now works.

## License

[Apache-2.0](./LICENSE) or whichever you choose
