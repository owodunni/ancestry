#!/usr/bin/env bash
# Claude Code Stop hook: runs each time the agent finishes replying. If there
# are changes and `pnpm run check` fails, exit 2 sends the errors back and the
# agent has to keep working until the checks pass.
set -uo pipefail
cd "$CLAUDE_PROJECT_DIR" || exit 0
if [ ! -d node_modules ]; then
  echo "Dependencies are not installed: run pnpm run setup" >&2
  exit 2
fi
if [ -z "$(git status --porcelain)" ] && git diff --quiet '@{upstream}' HEAD 2>/dev/null; then
  exit 0
fi
if ! out=$(pnpm run --silent check 2>&1); then
  printf 'pnpm run check failed. Fix every error below before finishing (do not weaken the checks):\n\n%s\n' "$(printf '%s' "$out" | grep -v '^Verifying dependencies' | head -100)" >&2
  exit 2
fi
