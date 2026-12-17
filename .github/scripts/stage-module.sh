#!/usr/bin/env bash
set -euo pipefail

target=$1
library=$2
asset="dist/nucleo-completion-module-${target}.${library##*.}"

mkdir -p dist
cp "$library" "$asset"
cat THIRD-PARTY-NOTICES LICENSE LICENSES/* > "$asset.licenses.txt"
if command -v sha256sum >/dev/null 2>&1; then
  sha256sum "$asset" > "$asset.sha256"
else
  shasum -a 256 "$asset" > "$asset.sha256"
fi
