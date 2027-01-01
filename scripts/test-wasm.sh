#!/usr/bin/env bash
# Run the tests of fast-xml and fast-html as WebAssembly, where an Int has 32
# bits. It needs ghc-wasm-meta: https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta
set -euo pipefail
cd "$(dirname "$0")/.."
# shellcheck disable=SC1090
source "${GHC_WASM_ENV:-$HOME/.ghc-wasm/env}"

options=(--builddir="$PWD/dist-wasm" --enable-tests --disable-benchmarks)
wasm32-wasi-cabal build "${options[@]}" fast-xml-test fast-html-test

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

# run the test suite $2 in the folder $1, where it finds its files
run() (
    program=$(wasm32-wasi-cabal list-bin -v0 "${options[@]}" "$2")
    cd "$1"
    wasmtime run --dir . --dir "$tmp::/tmp" -W max-wasm-stack=8388608 "$program"
)
run . fast-xml-test
run fast-html fast-html-test
