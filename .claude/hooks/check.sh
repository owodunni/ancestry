#!/usr/bin/env bash
# Blocks the end of a turn until the fast checks pass.
set -uo pipefail
cd "$CLAUDE_PROJECT_DIR" || exit 0
if [ ! -d node_modules ]; then
  echo "Dependencies are not installed: run npm run setup" >&2
  exit 2
fi
if [ -z "$(git status --porcelain)" ] && git diff --quiet '@{upstream}' HEAD 2>/dev/null; then
  exit 0
fi
if ! out=$(npm run --silent check:fast 2>&1); then
  printf 'npm run check:fast failed. Fix every error below before finishing (do not weaken the checks):\n\n%s\n' "$(printf '%s' "$out" | grep -v '^Verifying dependencies' | head -100)" >&2
  exit 2
fi
