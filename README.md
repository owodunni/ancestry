# ancestry

An Elm website built with Vite, deployed to Cloudflare on every push to `main`.

Needs Node (version in `.nvmrc`), pnpm (`corepack enable pnpm`), Go and ShellCheck.

```sh
pnpm run setup && pnpm run check
pnpm run dev # dev server with hot reloading
```

## Cloudflare

`wrangler.jsonc` describes the `ancestry` Worker: `dist/client` as static
assets, and the relay for shared trees (`worker/index.ts`, a Durable Object
per room). Vite builds both through `@cloudflare/vite-plugin`, and
`pnpm run dev` and `vite preview` run the relay locally in workerd.
Cloudflare's Git integration runs its defaults: `pnpm run build`, then
`npx wrangler deploy` on `main` and `npx wrangler preview` on other branches,
which needs the `previews` block. Previews also need _Builds for
non-production branches_ enabled in the Worker's build settings. CI waits for the live
site to serve the pushed commit (a `commit` meta tag), then runs the e2e
tests against it.
