#!/usr/bin/env bash
# Formats an edited .elm file and reports compile errors.
set -uo pipefail
cd "$CLAUDE_PROJECT_DIR" || exit 0
file=$(node -e 'let s="";process.stdin.on("data",d=>s+=d).on("end",()=>{const j=JSON.parse(s);process.stdout.write(j.tool_input?.file_path??"")})')
[[ "$file" == *.elm && -f "$file" ]] || exit 0
PATH="$PWD/node_modules/.bin:$PATH"
if ! command -v elm-format >/dev/null; then
  echo "Elm tools are not installed: run npm run setup" >&2
  exit 2
fi
if ! out=$(elm-format --yes "$file" 2>&1); then
  printf 'elm-format could not parse %s:\n%s\n' "$file" "$out" >&2
  exit 2
fi
case "$file" in
  "$CLAUDE_PROJECT_DIR"/src/*) compile=(elm make src/Main.elm --output=/dev/null) ;;
  "$CLAUDE_PROJECT_DIR"/tests/*) compile=(elm-test make) ;;
  *) exit 0 ;;
esac
if ! out=$("${compile[@]}" 2>&1); then
  printf 'Compiling failed after editing %s:\n%s\n' "$file" "$out" >&2
  exit 2
fi
