#!/usr/bin/env bash
# Before Claude finishes a turn, run the fast checks; on failure, Claude must fix them.
set -uo pipefail
cd "$CLAUDE_PROJECT_DIR" || exit 0
[ -d node_modules ] || exit 0
# Nothing changed since the last commit on the remote branch: nothing to check.
if [ -z "$(git status --porcelain)" ] && git diff --quiet '@{upstream}' HEAD 2>/dev/null; then
  exit 0
fi
if ! out=$(npm run --silent check:fast 2>&1); then
  printf 'npm run check:fast failed. Fix every error below before finishing (do not weaken the checks):\n\n%s\n' "$(printf '%s' "$out" | grep -v '^Verifying dependencies' | tail -80)" >&2
  exit 2
fi
exit 0
