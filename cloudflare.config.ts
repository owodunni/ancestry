import { defineConfig, exports } from "cf/config";
import * as entrypoint from "./worker/index.ts" with { type: "cf-worker" };

export default defineConfig({
  worker: {
    name: "ancestry",
    compatibilityDate: "2026-12-21",
    entrypoint,
    exports: { Room: exports.durableObject({ storage: "sqlite" }) },
  },
});
