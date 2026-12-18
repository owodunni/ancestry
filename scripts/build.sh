#!/usr/bin/env bash
set -euo pipefail
rm -rf dist
mkdir -p dist
elm make src/Main.elm --optimize --output=dist/elm.js
cp public/index.html dist/index.html
