# Architecture

## Current Pipeline

1. GHC loads `HvmPlugin.plugin`.
2. The plugin appends a `CoreDoPluginPass` in [src/HvmPlugin.hs](../src/HvmPlugin.hs).
3. The pass filters out GHC-internal bindings such as `$trModule`.
4. For each remaining top-level binding, the plugin first tries to lower a narrow top-level lambda subset directly to HVM2.
5. If lambda lowering does not apply, the plugin tries to evaluate the binding as a closed `Int` expression.
6. If evaluation succeeds, the binding is emitted as a concrete HVM2 literal.
7. If both strategies fail, the plugin falls back to direct rendering for the currently supported Core forms.
8. Unsupported forms degrade to `0`, and the plugin logs the original Core for that binding.

## Why There Is A Small Evaluator And A Tiny Lambda Lowerer

Real Core for simple Haskell like:

```haskell
inc x = x + 1
myTopVal = inc 41
```

already contains type arguments, dictionaries, and boxed `Int` constructors.

Trying to lower all of that directly to HVM2 in one step is too broad for this repo right now. The current implementation splits the problem in two:

- a tiny lambda lowerer handles top-level functions whose bodies are primitive `Int` arithmetic
- a small evaluator handles closed `Int` expressions that use local lambdas and helper calls
- boxed `Int` values can be unwrapped
- `+`, `-`, and `*` over `Int` can be reduced or rendered to the HVM2 forms Bend emits

That is enough to emit real HVM2 defs for `inc` and `add`, while still collapsing closed values like `myTopVal` and `addVal` to `42`.

## Current Supported Core Shapes

- `LitNumber`
- local `Var`
- current-module top-level `Var`
- `Lam`
- `App`
- simple `Let (NonRec ...)`
- trivial `Case ... [DEFAULT -> ...]`
- `Cast` and `Tick` are stripped
- primitive `Int` arithmetic over lambda parameters

## Deliberate Non-Goals For Now

- polymorphic lowering
- typeclass-preserving code generation
- user ADTs
- recursive lowering to real HVM function nets
- direct lowering of top-level lambda bodies that call other generated functions
- broad Haskell source compatibility

## Best Next Step

The next meaningful milestone is lowering top-level lambda bodies that call other generated functions, so definitions like `foo x = inc x` can stay in emitted HVM instead of relying on closed-expression evaluation.
