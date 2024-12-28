# ghc-hvm-plugin

An experimental GHC plugin to translate Haskell Core into HVM IR.

## Building

```bash
cabal update
cabal build
cabal install --lib --force-reinstalls

## Goals

- Intercept GHC Core
- Output `.hvm` code that can be run via `hvm run-c` or compiled to CUDA with `hvm gen-cu`

## Status

- Very early stage, nothing works yet!

## License

[Apache-2.0](./LICENSE) or whichever you choose

ghc Test -jplugin=HvmPlugin
