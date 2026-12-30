#!/usr/bin/env bash
set -euo pipefail
src=$(cd "$(dirname "$0")" && pwd)
circuit="$src/../lean"

"$circuit/check.sh"
cd "$src"
# Build in the circuit's package directory, so worktrees share Mathlib.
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
lake build
