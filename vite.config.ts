import { fileURLToPath } from "node:url";
import { defineConfig } from "vite";
import elm from "vite-plugin-elm";

export default defineConfig({
  // Relative asset URLs, so the site works under any path (GitHub Pages
  // serves it from /<repository>/).
  base: "./",
  plugins: [
    elm({
      debug: false,
      optimize: true,
      pathToElm: fileURLToPath(import.meta.resolve("elm/bin/elm")),
    }),
  ],
});
