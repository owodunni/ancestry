import AxeBuilder from "@axe-core/playwright";
import { expect, test, type Locator, type Page } from "@playwright/test";
import { readFile } from "node:fs/promises";
import { collectErrors, hartley, importFile, treeJsonIn } from "./helpers.ts";

// Stand-ins for Google: its two scripts, and the files API behind them.
const signInScript = `
  window.google = {
    ...window.google,
    accounts: { oauth2: { initTokenClient: (config) => ({
      requestAccessToken: () => {
        document.body.dataset.scope = config.scope;
        setTimeout(() => window.signInFails
          ? config.error_callback({ type: window.signInFails })
          : config.callback({ access_token: "a-token", expires_in: "3599" }));
      },
    }) } },
  };`;

const pickerScript = `
  class DocsView {
    setIncludeFolders() { return this; }
    setMode() { return this; }
  }
  class PickerBuilder {
    addView() { return this; }
    setOAuthToken(token) { this.token = token; return this; }
    setDeveloperKey(key) { this.key = key; return this; }
    setAppId(id) { this.appId = id; return this; }
    setCallback(callback) { this.callback = callback; return this; }
    build() { return this; }
    setVisible() {
      const picker = document.createElement("div");
      picker.id = "fake-picker";
      picker.dataset.setUp = [this.token, this.key, this.appId].join(" ");
      const choice = (label, answer) => {
        const button = document.createElement("button");
        button.textContent = label;
        button.onclick = () => { picker.remove(); this.callback(answer); };
        picker.append(button);
      };
      choice("hartley.json", { action: "picked", docs: [{ id: "file-1", name: "hartley.json" }] });
      choice("Cancel", { action: "cancel" });
      picker.style = "position: fixed; inset: 0; z-index: 1001";
      document.body.append(picker);
    }
  }
  window.gapi = { load: (name, { callback }) => {
    window.google = {
      ...window.google,
      picker: { DocsView, PickerBuilder, ViewId: {}, DocsViewMode: {} },
    };
    callback();
  } };`;

const fromAnyOrigin = {
  "access-control-allow-origin": "*",
  "access-control-expose-headers": "Location",
};

interface Uploaded {
  metadata: unknown;
  content: Buffer | null;
  authorization: string | undefined;
}

async function openWithGoogle(page: Page): Promise<Uploaded> {
  const uploaded: Uploaded = {
    metadata: null,
    content: null,
    authorization: undefined,
  };
  await page.route(
    (url) => url.pathname === "/",
    async (route) => {
      const response = await route.fetch();
      const html = await response.text();
      await route.fulfill({
        response,
        body: html.replace(
          "<head>",
          `<head><meta name="google-client-id" content="123-abc.apps.googleusercontent.com"><meta name="google-api-key" content="a-key">`,
        ),
      });
    },
  );
  await page.route("https://accounts.google.com/gsi/client", (route) =>
    route.fulfill({ contentType: "text/javascript", body: signInScript }),
  );
  await page.route("https://apis.google.com/js/api.js", (route) =>
    route.fulfill({ contentType: "text/javascript", body: pickerScript }),
  );
  await page.route(
    "https://www.googleapis.com/drive/v3/files/file-1?alt=media*",
    async (route) => {
      await route.fulfill({
        headers: fromAnyOrigin,
        body: await readFile(hartley),
      });
    },
  );
  await page.route(
    "https://www.googleapis.com/upload/drive/v3/files?*",
    async (route) => {
      uploaded.metadata = route.request().postDataJSON();
      uploaded.authorization = route.request().headers()["authorization"];
      await route.fulfill({
        headers: {
          ...fromAnyOrigin,
          Location: "https://www.googleapis.com/upload/session-1",
        },
      });
    },
  );
  await page.route(
    "https://www.googleapis.com/upload/session-1",
    async (route) => {
      uploaded.content = route.request().postDataBuffer();
      await route.fulfill({
        headers: fromAnyOrigin,
        json: {
          name: "hartley.ancestry",
          webViewLink: "https://drive.google.com/file/d/new/view",
        },
      });
    },
  );
  await page.goto("./");
  return uploaded;
}

async function chooseDrive(page: Page, action: string): Promise<void> {
  await page.getByRole("button", { name: action }).click();
  await page.getByRole("button", { name: "Google Drive" }).click();
}

function driveStatus(page: Page): Locator {
  return page.getByRole("status").filter({ hasText: "Google Drive" });
}

test("imports a tree picked from Google Drive", async ({ page }) => {
  const errors = collectErrors(page);
  await openWithGoogle(page);

  await chooseDrive(page, "Import…");
  await expect(driveStatus(page)).toHaveText("Opening from Google Drive…");
  await expect(page.locator("#fake-picker")).toHaveAttribute(
    "data-set-up",
    "a-token a-key 123",
  );
  await expect(page.locator("body")).toHaveAttribute(
    "data-scope",
    "https://www.googleapis.com/auth/drive.file",
  );
  await page.getByRole("button", { name: "hartley.json" }).click();

  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "The Hartley family",
  );
  await expect(page.locator(".card")).toHaveCount(15);
  await expect(driveStatus(page)).toBeHidden();
  expect(errors).toEqual([]);
});

test("changing your mind in the Google Drive picker leaves everything as it was", async ({
  page,
}) => {
  await openWithGoogle(page);
  await chooseDrive(page, "Import…");
  await page.getByRole("button", { name: "Cancel" }).click();

  await expect(driveStatus(page)).toBeHidden();
  await expect(page.getByRole("alert")).toBeHidden();
  await expect(page.getByRole("heading", { level: 1 })).toHaveText("Ancestry");
});

test("exports the tree to Google Drive, and links to it there", async ({
  page,
}) => {
  const errors = collectErrors(page);
  const uploaded = await openWithGoogle(page);
  await importFile(page, hartley);

  await chooseDrive(page, "Export…");
  await expect(driveStatus(page)).toHaveText(
    "Saved hartley.ancestry to Google Drive.",
  );
  await expect(
    page.getByRole("link", { name: "hartley.ancestry" }),
  ).toHaveAttribute("href", "https://drive.google.com/file/d/new/view");

  expect(uploaded.metadata).toEqual({
    name: "hartley.ancestry",
    mimeType: "application/zip",
  });
  expect(uploaded.authorization).toBe("Bearer a-token");
  expect(treeJsonIn(uploaded.content ?? Buffer.alloc(0))).toEqual(
    JSON.parse(await readFile(hartley, "utf8")),
  );
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);
  expect(errors).toEqual([]);

  await page.getByRole("button", { name: "Dismiss" }).click();
  await expect(driveStatus(page)).toBeHidden();
});

test("a blocked sign-in window says what to do about it", async ({ page }) => {
  await openWithGoogle(page);
  await importFile(page, hartley);
  await page.evaluate(() =>
    Object.assign(window, { signInFails: "popup_failed_to_open" }),
  );
  await chooseDrive(page, "Export…");
  await expect(page.getByRole("alert")).toContainText("Allow pop-ups");
});

test("a file Google Drive will not take says so", async ({ page }) => {
  await openWithGoogle(page);
  await page.route(
    "https://www.googleapis.com/upload/drive/v3/files?*",
    (route) => route.fulfill({ status: 403, headers: fromAnyOrigin }),
  );
  await importFile(page, hartley);
  await chooseDrive(page, "Export…");
  await expect(page.getByRole("alert")).toHaveText(
    "hartley.ancestry could not be saved to Google Drive.",
  );
});
