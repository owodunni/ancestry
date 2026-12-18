import { defineConfig, devices } from "@playwright/test";

// Set BASE_URL to test a deployed site; otherwise dist/ is served locally.
const deployedUrl = process.env["BASE_URL"];
const localUrl = "http://127.0.0.1:4173/";

export default defineConfig({
  testDir: "e2e",
  forbidOnly: true,
  retries: 0,
  reporter: process.env["CI"] === undefined ? "list" : [["list"], ["github"]],
  use: { baseURL: deployedUrl ?? localUrl, trace: "off" },
  ...(deployedUrl === undefined && {
    webServer: { command: "node scripts/serve.ts dist 4173", url: localUrl },
  }),
  projects: [{ name: "chromium", use: { ...devices["Desktop Chrome"] } }],
});
