# Agent guide

This repository is an Elm website deployed to GitHub Pages. The tooling is
deliberately strict so that mistakes fail loudly and early. Treat every warning
as an error.

## The one command

```sh
npm run check
```

Run it before every commit. It must pass. CI runs the same steps and blocks the
merge if any fail. `npm run check:fast` skips the browser tests.

| Step             | Command                   | What it enforces                                                                   |
| ---------------- | ------------------------- | ---------------------------------------------------------------------------------- |
| Elm formatting   | `npm run lint:elm-format` | `elm-format` output, byte for byte                                                 |
| Elm review       | `npm run lint:elm-review` | No unused code, no `Debug`, docs, type annotations, simplify                       |
| Other formatting | `npm run lint:prettier`   | Prettier for HTML, TS, JSON, YAML, Markdown                                        |
| TypeScript types | `npm run lint:types`      | strictest `tsc` over every `.ts` file                                              |
| TypeScript lint  | `npm run lint:eslint`     | typescript-eslint strict + stylistic (type-aware), Playwright rules, zero warnings |
| Build            | `npm run build`           | `elm make --optimize` (also rejects any `Debug` use)                               |
| Unit tests       | `npm test`                | `elm-test`                                                                         |
| End-to-end tests | `npm run test:e2e`        | Playwright: page renders, no console errors or warnings                            |

`npm run format` fixes formatting. `npx elm-review --fix-all` applies the
automatic fixes elm-review offers; read the diff afterwards.

## Rules

- Never weaken a check to get green: do not disable an elm-review rule, add an
  ignore, loosen `tsconfig.json`, skip a test or relax the CI workflow. Fix the
  code. If a rule is genuinely wrong for this project, change it in
  `review/src/ReviewConfig.elm` with a comment saying why, in its own commit.
- Every new behaviour gets a test: `elm-test` for logic and views
  (`tests/`), Playwright for what a visitor sees in the browser (`e2e/`).
- Every top-level Elm value has a type annotation and a doc comment.
- Add Elm dependencies with `npx elm install <package>`, never by editing
  `elm.json` by hand; elm-review fails on unused ones.
- Keep `elm.json` and `review/elm.json` out of Prettier: Elm owns their format.

## Layout

```
src/            Elm application (entry point: src/Main.elm)
tests/          elm-test unit tests
e2e/            Playwright end-to-end tests
public/         Static files copied into the build (index.html)
review/         elm-review configuration
scripts/        Build script and the static server used by e2e tests
dist/           Build output (git-ignored); this is what gets deployed
```

## Deployment

Every push to `main` that passes CI is deployed to GitHub Pages by
`.github/workflows/ci.yml`. Pull requests run the checks only.
