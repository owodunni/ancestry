import { execFileSync } from "node:child_process";
import { fileURLToPath } from "node:url";
import { cloudflare } from "@cloudflare/vite-plugin";
import tailwindcss from "@tailwindcss/vite";
import { defineConfig, type Plugin } from "vite";
import elm from "vite-plugin-elm";

// CI waits for the live site to name the commit it pushed before testing it.
function commitMetaTag(): Plugin {
  const commit = execFileSync("git", ["rev-parse", "HEAD"], {
    encoding: "utf8",
  }).trim();
  return {
    name: "commit-meta-tag",
    transformIndexHtml: () => [
      {
        tag: "meta",
        attrs: { name: "commit", content: commit },
        injectTo: "head",
      },
    ],
  };
}

export default defineConfig({
  plugins: [
    tailwindcss(),
    elm({
      debug: false,
      optimize: true,
      pathToElm: fileURLToPath(import.meta.resolve("elm/bin/elm")),
    }),
    commitMetaTag(),
    cloudflare(),
  ],
});
