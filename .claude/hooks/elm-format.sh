#!/usr/bin/env bash
# After Claude edits an .elm file, format it and report compile errors right away.
set -uo pipefail
cd "$CLAUDE_PROJECT_DIR" || exit 0
file=$(node -e 'let s="";process.stdin.on("data",d=>s+=d).on("end",()=>{const j=JSON.parse(s);process.stdout.write(j.tool_input?.file_path??"")})')
case "$file" in
  *.elm) ;;
  *) exit 0 ;;
esac
[ -f "$file" ] && [ -x node_modules/.bin/elm-format ] || exit 0
case "$file" in
  */review/*) exit 0 ;;
esac
if ! out=$(npx --no-install elm-format --yes "$file" 2>&1); then
  printf 'elm-format could not parse %s:\n%s\n' "$file" "$out" >&2
  exit 2
fi
if [[ "$file" == "$CLAUDE_PROJECT_DIR/src/"* ]]; then
  if ! out=$(npx --no-install elm make src/Main.elm --output=/dev/null 2>&1); then
    printf 'elm make failed after editing %s:\n%s\n' "$file" "$out" >&2
    exit 2
  fi
fi
exit 0
