#!/bin/sh
set -eu

REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
# Allow a checkout-local WABT distribution without changing the user's PATH.
if [ -d "$REPO_ROOT/target/wabt/bin" ]; then
  export PATH="$PATH:$REPO_ROOT/target/wabt/bin"
fi
if [ -x "$REPO_ROOT/target/release/wasm-krs-compare" ]; then
  exec "$REPO_ROOT/target/release/wasm-krs-compare" wabt "$@"
elif [ -x "$REPO_ROOT/target/debug/wasm-krs-compare" ]; then
  exec "$REPO_ROOT/target/debug/wasm-krs-compare" wabt "$@"
else
  printf '{"end":"unavailable","readings":[],"reason":"wasm-krs-compare binary not built; run `cargo build -p wasm-krs-compare`"}\n'
fi
