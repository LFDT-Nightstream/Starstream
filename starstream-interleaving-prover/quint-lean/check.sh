#!/usr/bin/env bash
# Run the experimental Quint proof separately from the circuit's default Lake build.
set -euo pipefail
src=$(cd "$(dirname "$0")" && pwd)
circuit="$src/../lean"
out="$src/../../target/quint-lean-436"
repo="$out/quint"
rev=42c827c624e59ec82d3f06ecc3d4031290888fd1

if [[ $(quint --version) != 0.35.0 ]]; then
    echo "Run with Quint 0.35.0 on PATH (see README.md)." >&2
    exit 1
fi

mkdir -p "$out"
if [[ ! -d "$repo/.git" ]]; then
    git init -q "$repo"
fi
if ! git -C "$repo" rev-parse --verify -q HEAD >/dev/null; then
    git -C "$repo" fetch --depth 1 https://github.com/quint-co/quint.git "$rev"
    git -C "$repo" checkout --detach FETCH_HEAD
fi
if [[ $(git -C "$repo" rev-parse HEAD) != "$rev" ]]; then
    echo "Expected Quint $rev in $repo" >&2
    exit 1
fi

apply_port() {
    local checkout=$1 patch="$src/port/$2.patch"
    if ! git -C "$checkout" apply --reverse --check "$patch" 2>/dev/null; then
        git -C "$checkout" apply "$patch"
    fi
}

apply_port "$repo" quint
cd "$repo/lean"
cmp lean-toolchain "$circuit/lean-toolchain"
lake env true # Materialize the revisions in the patched Lake manifest.
for dep in auto lentil veil; do
    apply_port "$PWD/.lake/packages/$dep" "$dep"
done
lake build Quint

"$circuit/check.sh"
cd "$src"
# Reuse the prepared checkouts, including the local Veil/Lentil/auto port.
mkdir -p .lake/packages
for pkg in "$repo"/lean/.lake/packages/* "$circuit"/.lake/packages/*; do
    link=".lake/packages/${pkg##*/}"
    if [[ ! -e "$link" ]]; then
        ln -s "$pkg" "$link"
    fi
done
# Keep the editor independent of the shell's Quint version.
quint compile --target json --flatten=false --main signer_probe --init init --step step signer.qnt > .lake/signer.json
mv .lake/signer.json signer.json
# Build the project imports and re-elaborate even when only the Quint spec changed.
lake lean TraceRefinement.lean
