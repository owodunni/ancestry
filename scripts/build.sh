#!/usr/bin/env bash
# Production build into dist/. --optimize also fails the build on any Debug usage.
set -euo pipefail
rm -rf dist
mkdir -p dist
elm make src/Main.elm --optimize --output=dist/elm.js
cp public/index.html dist/index.html
