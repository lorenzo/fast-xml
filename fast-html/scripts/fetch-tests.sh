#!/usr/bin/env bash
# Download the tests that the test suite reads: the html5lib tests, for the
# tokenizer, and the web platform tests for tree construction.
set -euo pipefail
cd "$(dirname "$0")/.."

html5lib=c5495c539ca8a79c3c5107f5f14010bcff9a35d5
mkdir -p test/html5lib-tests
curl -fsSL "https://github.com/html5lib/html5lib-tests/archive/$html5lib.tar.gz" |
    tar -xz -C test/html5lib-tests --strip-components=1
echo "html5lib tests extracted to fast-html/test/html5lib-tests"

# only the directory that is needed: all of it is more than a gigabyte
wpt=2aa891eb3024f058cba64dd21b947b49320ecafd
git init -q test/wpt
git -C test/wpt sparse-checkout set html/syntax/parsing/resources
git -C test/wpt fetch -q --depth 1 --filter=blob:none https://github.com/web-platform-tests/wpt "$wpt"
git -C test/wpt -c advice.detachedHead=false checkout -q FETCH_HEAD
echo "web platform tests checked out in fast-html/test/wpt"
