#!/bin/sh
set -eu

REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
if [ -x "$REPO_ROOT/target/release/wasm-krs-compare" ]; then
  exec "$REPO_ROOT/target/release/wasm-krs-compare" wasmtime --component-model-implements
elif [ -x "$REPO_ROOT/target/debug/wasm-krs-compare" ]; then
  exec "$REPO_ROOT/target/debug/wasm-krs-compare" wasmtime --component-model-implements
else
  printf '{"end":"unavailable","readings":[],"reason":"wasm-krs-compare binary not built; run `cargo build -p wasm-krs-compare`"}\n'
fi
