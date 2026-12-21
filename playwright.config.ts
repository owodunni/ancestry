import { defineConfig, devices } from "@playwright/test";

// Set BASE_URL to test a deployed site; otherwise `vite preview` serves the
// build, the relay for shared trees included.
const deployedUrl = process.env["BASE_URL"];
const port = 4173;
const localUrl = `http://127.0.0.1:${String(port)}/`;

export default defineConfig({
  testDir: "e2e",
  forbidOnly: true,
  retries: 0,
  reporter: process.env["CI"] === undefined ? "list" : [["list"], ["github"]],
  use: { baseURL: deployedUrl ?? localUrl, trace: "off" },
  ...(deployedUrl === undefined && {
    webServer: {
      command: `vite preview --host 127.0.0.1 --port ${String(port)} --strictPort`,
      url: localUrl,
    },
  }),
  projects: [{ name: "chromium", use: { ...devices["Desktop Chrome"] } }],
});
