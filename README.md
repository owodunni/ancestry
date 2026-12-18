# ancestry

An Elm website, deployed to GitHub Pages.

## Development

Requires Node.js 26 or later (see `.nvmrc`).

```sh
npm ci            # install tools (Elm, elm-test, elm-review, Playwright, ...)
npm run build     # build the site into dist/
npm run check     # every lint, build and test step that CI runs
```

Open `dist/index.html` after a build, or run `node scripts/serve.ts dist 4173`
and visit http://127.0.0.1:4173.

See [AGENTS.md](AGENTS.md) for the full list of checks and the rules for
contributing.
