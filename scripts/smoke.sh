#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
GENERATED_HVM="$ROOT_DIR/generated.hvm"

cd "$ROOT_DIR"

for cmd in ghc hvm; do
  if ! command -v "$cmd" >/dev/null 2>&1; then
    echo "missing required command: $cmd" >&2
    exit 1
  fi
done

echo "==> compile plugin module"
ghc -package-env - -package ghc -package directory -package containers -i./src -dynamic-too -fforce-recomp -c src/HvmPlugin.hs

run_case() {
  local source_file="$1"
  local expected_hvm="$2"

  echo "==> run plugin on ${source_file}"
  ghc -package-env - -package ghc -package directory -package containers -i./src -fplugin=HvmPlugin -fforce-recomp -c -i./scratch "$source_file"

  echo "==> compare generated HVM"
  cmp "$GENERATED_HVM" "$expected_hvm"

  echo "==> hvm run generated.hvm"
  local output
  output="$(hvm run "$GENERATED_HVM")"
  printf '%s\n' "$output"

  if ! grep -q "Result: 42" <<<"$output"; then
    echo "unexpected hvm output for ${source_file}" >&2
    exit 1
  fi
}

run_case "scratch/Main.hs" "$ROOT_DIR/examples/main.expected.hvm"
run_case "scratch/Add.hs" "$ROOT_DIR/examples/add.expected.hvm"
