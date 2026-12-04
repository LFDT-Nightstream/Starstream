#!/usr/bin/env bash
# Export the prover's one-step circuit and check the Lean proofs against it.
set -euo pipefail
caller_dir=$PWD
cd "$(dirname "$0")"

python3 - <<'PINS'
import json
import tomllib
from pathlib import Path

def named(entries, name):
    matches = [entry for entry in entries if entry["name"] == name]
    if len(matches) != 1:
        raise SystemExit(f"Expected one {name} entry, found {len(matches)}")
    return matches[0]

cargo = named(tomllib.loads(Path("../../Cargo.lock").read_text())["package"], "neo-application")
lake = named(tomllib.loads(Path("lakefile.toml").read_text())["require"], "nightstream_fprime")
locked = named(json.loads(Path("lake-manifest.json").read_text())["packages"], "nightstream_fprime")

source, _, cargo_rev = cargo.get("source", "").rpartition("#")
if not (cargo_rev and source.split("?")[0] == "git+" + lake["git"]
        and locked["url"] == lake["git"] and cargo_rev == lake["rev"] == locked["rev"]):
    raise SystemExit(f"Nightstream pin mismatch: Cargo.lock={cargo.get('source')}, "
                     f"lakefile.toml={lake['git']}#{lake['rev']}, "
                     f"lake-manifest.json={locked['url']}#{locked['rev']}")
PINS

# Keep an existing Lake-managed directory. An explicit override must either
# designate that directory or take effect through a symlink.
packages=${STARSTREAM_LAKE_PACKAGES:-$(git rev-parse --path-format=absolute --git-common-dir)/lake-packages}
[[ $packages = /* ]] || packages="$caller_dir/$packages"
if [[ -d .lake/packages && ! -L .lake/packages ]]; then
    if [[ -n ${STARSTREAM_LAKE_PACKAGES:-} && ! .lake/packages -ef "$packages" ]]; then
        echo "Move the existing $PWD/.lake/packages directory aside to use $packages." >&2
        exit 1
    fi
else
    mkdir -p "$packages" .lake
    packages=$(cd "$packages" && pwd -P)
    if [[ ! .lake/packages -ef "$packages" ]]; then
        ln -sfn "$packages" .lake/packages
    fi
fi

rm -rf StarstreamCircuit StarstreamCircuit.lean
cargo run --locked -p starstream-interleaving-prover --example export_lean -- "$PWD"

lake exe cache get
lake build --wfail
