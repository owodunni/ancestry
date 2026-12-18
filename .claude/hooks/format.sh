#!/usr/bin/env bash
# Claude Code PostToolUse hook: runs after every file edit. Formats the edited
# file and reports errors straight away (exit 2 shows them to the agent).
#   .elm: elm-format, then compile the app or the tests.
#   .ts:  eslint --fix, then Prettier; remaining ESLint errors are reported.
#   rest: Prettier, if it knows the file type.
set -uo pipefail
cd "$CLAUDE_PROJECT_DIR" || exit 0
file=$(node -e 'let s="";process.stdin.on("data",d=>s+=d).on("end",()=>{const j=JSON.parse(s);process.stdout.write(j.tool_input?.file_path??"")})')
[[ -f "$file" ]] || exit 0
PATH="$PWD/node_modules/.bin:$PATH"
if ! command -v elm-format >/dev/null; then
  echo "Dependencies are not installed: run pnpm run setup" >&2
  exit 2
fi
fail() {
  printf '%s\n%s\n' "$1" "$2" >&2
  exit 2
}
case "$file" in
  *.elm)
    out=$(elm-format --yes "$file" 2>&1) || fail "elm-format could not parse $file:" "$out"
    case "$file" in
      "$CLAUDE_PROJECT_DIR"/src/*) compile=(elm make src/Main.elm --output=/dev/null) ;;
      "$CLAUDE_PROJECT_DIR"/tests/*) compile=(elm-test make) ;;
      *) exit 0 ;;
    esac
    out=$("${compile[@]}" 2>&1) || fail "Compiling failed after editing $file:" "$out"
    ;;
  *.ts)
    lint=$(eslint --flag unstable_native_nodejs_ts_config --no-warn-ignored --max-warnings 0 --fix "$file" 2>&1)
    lint_status=$?
    out=$(prettier --write --log-level warn "$file" 2>&1) || fail "Prettier failed on $file:" "$out"
    [ "$lint_status" -eq 0 ] || fail "ESLint errors in $file:" "$lint"
    ;;
  *)
    out=$(prettier --write --ignore-unknown --log-level warn "$file" 2>&1) ||
      fail "Prettier failed on $file:" "$out"
    ;;
esac
