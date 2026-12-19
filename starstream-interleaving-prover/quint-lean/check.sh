#!/usr/bin/env bash
# Run the experimental Quint proof separately from the circuit's default Lake build.
set -euo pipefail
src=$(cd "$(dirname "$0")" && pwd)
circuit="$src/../lean"

# The CLI pinned by the specification's package-lock.json.
quint="$src/../../starstream-interleaving-spec/node_modules/.bin/quint"
if [[ ! -x $quint ]]; then
    echo "Run \`npm ci\` in starstream-interleaving-spec to install the pinned Quint CLI." >&2
    exit 1
fi
if [[ $("$quint" --version) != 0.35.0 ]]; then
    echo "The quint-lean revision in lakefile.toml matches CLI 0.35.0; update it with the CLI." >&2
    exit 1
fi

"$circuit/check.sh"
cd "$src"
# Build in the circuit's package directory, so worktrees share Mathlib, Veil and Quint.
if [[ ! -d .lake/packages || -L .lake/packages ]]; then
    mkdir -p .lake
    ln -sfn "$(cd "$circuit/.lake/packages" && pwd -P)" .lake/packages
fi
# Two projects check out into that directory, so they must lock shared packages to one revision.
python3 - "$circuit" . <<'PINS'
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
lake lean VerifierFixtures.lean
