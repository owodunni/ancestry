# Agent guide

- Run `pnpm run check` before every commit; it must pass. CI runs exactly this.
  `pnpm run format` fixes formatting.
- Never weaken a check to get green (disabling a rule, adding an ignore,
  loosening a config, skipping a test). Fix the code.
- Every new behaviour gets a test: `tests/` (elm-test) for logic and views,
  `e2e/` (Playwright) for what a visitor sees.
- Add Elm packages with `pnpm exec elm install <package>`; never edit `elm.json` by
  hand.
