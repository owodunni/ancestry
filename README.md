# ancestry

An Elm website built with Vite, deployed to GitHub Pages on every push to `main`.

Needs Node (version in `.nvmrc`), pnpm (`corepack enable pnpm`), Go and ShellCheck.

```sh
pnpm run setup && pnpm run check
pnpm run dev # dev server with hot reloading
```

## Cloudflare

`wrangler.jsonc` serves `dist` as static assets from the `ancestry` Worker.
Cloudflare's Git integration builds with `pnpm run build`, then runs
`pnpm run deploy` on `main` and `pnpm run deploy:preview` on other branches,
which uploads a preview version with its own URL.
