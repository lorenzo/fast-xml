#!/usr/bin/env bash
# Download the W3C XML Conformance Test Suite into test/xmlts (used by the test suite).
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p test/xmlts
curl -fsSL https://www.w3.org/XML/Test/xmlts20130923.tar.gz | tar -xz -C test/xmlts
echo "W3C XML test suite extracted to test/xmlts/xmlconf"
