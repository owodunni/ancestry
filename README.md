# ancestry

An Elm website built with Vite, deployed to Cloudflare on every push to `main`.

Needs Node (version in `.nvmrc`), pnpm (`corepack enable pnpm`), Go and ShellCheck.

```sh
pnpm run setup && pnpm run check
pnpm run dev # dev server with hot reloading
```

## Cloudflare

`cloudflare.config.ts` describes the `ancestry` Worker: the built site as
static assets, and the relay for shared trees (`worker/index.ts`, a Durable
Object per room). Vite builds both through `@cloudflare/vite-plugin`, and
`pnpm run dev` and `vite preview` run the relay locally in workerd.
Cloudflare's Git integration deploys with `npx cf deploy` on `main` and
`npx cf previews deploy` on other branches; each builds first. Previews also
need _Builds for non-production branches_ enabled in the Worker's build
settings. CI waits for the live
site to serve the pushed commit (a `commit` meta tag), then runs the e2e
tests against it.

## Google Drive

Importing from and exporting to Google Drive needs two keys, given to the
build as environment variables. Without them the site works, with Google
Drive greyed out. In a [Google Cloud](https://console.cloud.google.com)
project:

1. Enable the Google Drive API and the Google Picker API.
2. Set up the OAuth consent screen with the scope
   `https://www.googleapis.com/auth/drive.file`, and publish it.
3. Create an OAuth client ID of type "Web application", with the site's
   address (and `http://localhost:5173` for development) as authorised
   JavaScript origins. This is `GOOGLE_CLIENT_ID`.
4. Create an API key, restricted to the Google Picker API and to the websites
   `<the site's address>/*` and `https://docs.google.com/*` (the picker runs
   there, and calls the key invalid without it). This is `GOOGLE_API_KEY`.

Set both as build variables in the Worker's build settings on Cloudflare, or
in `.env.local` for development. Both end up in the page for anyone to read,
as Google intends; the restrictions are what protect them.
