#!/usr/bin/env bash
# Export the prover's one-step circuit and check the Lean proofs against it.
set -euo pipefail
caller_dir=$PWD
cd "$(dirname "$0")"

../../scripts/fetch-nightstream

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
