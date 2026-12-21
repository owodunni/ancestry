# Agent guide

- Run `pnpm run check` before every commit; it must pass. CI runs exactly this.
  `pnpm run format` fixes formatting.
- Never weaken a check to get green (disabling a rule, adding an ignore,
  loosening a config, skipping a test). Fix the code.
- Name things so the code explains itself instead of adding comments. Comment
  only what the code cannot say: a why, a constraint, a workaround.
- Every new behaviour gets a test: `tests/` (elm-test) for logic and views,
  `e2e/` (Playwright) for what a visitor sees.
- Write a property (`Test.fuzz`) when a rule needs no particular input:
  round trips, order not mattering, nothing lost, nothing overlapping. Use
  an example test for a specific expected output. Shared fuzzers (trees,
  documents, edits) live in `tests/Fuzzers.elm`; one module's fuzzers stay
  in its test. A counterexample that is a bug: fix it and keep the shrunk
  case as an example test. One outside current work: note it under its task
  in `docs/TASKS.md` and run the property on a narrower, named fuzzer (like
  `Fuzzers.treeWithOneMarriageEach`) until that task is done.
- Add Elm packages with `pnpm exec elm install <package>`; never edit `elm.json` by
  hand.
- Work comes from `docs/TASKS.md`; tick a task off in the same commit that
  finishes it. `docs/PRODUCT.md` has the goals.
- If Elm fails with "PROBLEM DOWNLOADING PACKAGE" (sandboxes that block
  GitHub zipballs), `git clone --depth 1 --branch <version>` the package's
  repo into `~/.elm/0.19.3/packages/<author>/<name>/<version>` instead.
