#!/usr/bin/env bash
# Run the experimental Quint proof separately from the circuit's default Lake build.
set -euo pipefail
src=$(cd "$(dirname "$0")" && pwd)
circuit="$src/../lean"
# The patched Quint checkout and its Lake packages sit next to the shared git
# directory, like the circuit's packages, so worktrees reuse them.
out=${STARSTREAM_QUINT_LEAN:-$(git -C "$src" rev-parse --path-format=absolute --git-common-dir)/quint-lean}
repo="$out/quint"
rev=42c827c624e59ec82d3f06ecc3d4031290888fd1

# The CLI pinned by the specification's package-lock.json.
quint="$src/../../starstream-interleaving-spec/node_modules/.bin/quint"
if [[ ! -x $quint ]]; then
    echo "Run \`npm ci\` in starstream-interleaving-spec to install the pinned Quint CLI." >&2
    exit 1
fi
if [[ $("$quint" --version) != 0.35.0 ]]; then
    echo "The Quint checkout below matches CLI 0.35.0; update \$rev and the port with the CLI." >&2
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
ln -sfn "$repo" .lake/quint
for pkg in "$repo"/lean/.lake/packages/* "$circuit"/.lake/packages/*; do
    link=".lake/packages/${pkg##*/}"
    if [[ ! -e $link || -L $link ]]; then
        ln -sfn "$pkg" "$link"
    fi
done
# A package shared by the three Lake projects must be locked to one revision.
python3 - "$repo/lean" "$circuit" . <<'PINS'
import json, sys
revs = {}
for project in sys.argv[1:]:
    for package in json.load(open(f"{project}/lake-manifest.json"))["packages"]:
        if "rev" in package:
            revs.setdefault(package["name"], {})[project] = package["rev"]
mismatched = {name: pins for name, pins in revs.items() if len(set(pins.values())) > 1}
if mismatched:
    raise SystemExit(f"Lake manifests disagree: {json.dumps(mismatched, indent=2)}")
PINS
# Keep the editor independent of the shell's Quint version.
"$quint" compile --target json --flatten=false --main lean_bridge --init init --step step lean_bridge.qnt > .lake/lean_bridge.json
mv .lake/lean_bridge.json lean_bridge.json
# Build the project imports and re-elaborate even when only the Quint spec changed.
lake lean TraceRefinement.lean
