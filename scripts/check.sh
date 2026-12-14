#!/usr/bin/env bash
# Every check to run before committing: the test suite, the same suite in
# the testing build (bounds checks on array primitives, and yield points so
# that a hang fails its test instead of stopping the run), and the
# inspection tests on the optimised Core. Run from the repository root.
# The W3C conformance and fuzz tests need scripts/fetch-xmlts.sh first.
set -euo pipefail

echo "== test suite"
cabal test -v0 fast-xml-test

echo "== test suite, testing build (-f check-bounds)"
cabal test -v0 --builddir=dist-check -f check-bounds fast-xml-test

echo "== inspection tests"
cabal build -v0 fast-xml-inspection
