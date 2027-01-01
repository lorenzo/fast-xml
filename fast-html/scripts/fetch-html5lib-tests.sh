#!/usr/bin/env bash
# Download the html5lib tests into test/html5lib-tests (used by the test suite).
set -euo pipefail
cd "$(dirname "$0")/.."
commit=c5495c539ca8a79c3c5107f5f14010bcff9a35d5
mkdir -p test/html5lib-tests
curl -fsSL "https://github.com/html5lib/html5lib-tests/archive/$commit.tar.gz" |
    tar -xz -C test/html5lib-tests --strip-components=1
echo "html5lib tests extracted to fast-html/test/html5lib-tests"
