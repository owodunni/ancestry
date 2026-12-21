# ancestry

An Elm website built with Vite, deployed to Cloudflare on every push to `main`.

Needs Node (version in `.nvmrc`), pnpm (`corepack enable pnpm`), Go and ShellCheck.

```sh
pnpm run setup && pnpm run check
pnpm run dev # dev server with hot reloading
```

## Cloudflare

`wrangler.jsonc` serves `dist` as static assets from the `ancestry` Worker.
Cloudflare's Git integration runs its defaults: `pnpm run build`, then
`npx wrangler deploy` on `main` and `npx wrangler versions upload` (a preview
URL) on other branches. Previews need _Builds for non-production branches_
enabled in the Worker's build settings, and Cloudflare's GitHub app installed
on this repository to post the preview link on pull requests. CI waits for the live
site to serve the pushed commit (a `commit` meta tag), then runs the e2e
tests against it.
