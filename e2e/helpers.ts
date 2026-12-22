import { expect, type Download, type Page } from "@playwright/test";
import path from "node:path";
import { inflateRawSync } from "node:zlib";

export const hartley = path.join(
  import.meta.dirname,
  "fixtures",
  "hartley.json",
);

export interface Upload {
  name: string;
  mimeType: string;
  buffer: Buffer;
}

// Export always writes tree.json first, deflated.
export function treeJsonIn(archive: Buffer): unknown {
  const nameLength = archive.readUInt16LE(26);
  expect(archive.toString("utf8", 30, 30 + nameLength)).toBe("tree.json");
  const contentStart = 30 + nameLength + archive.readUInt16LE(28);
  return JSON.parse(
    inflateRawSync(archive.subarray(contentStart)).toString("utf8"),
  );
}

export function collectErrors(page: Page): string[] {
  const errors: string[] = [];
  page.on("pageerror", (error) => errors.push(error.message));
  page.on("console", (message) => {
    if (message.type() === "error" || message.type() === "warning") {
      errors.push(`${message.type()}: ${message.text()}`);
    }
  });
  return errors;
}

export async function importFile(
  page: Page,
  file: string | Upload,
): Promise<void> {
  const chooser = page.waitForEvent("filechooser");
  await page.getByRole("button", { name: "Import…" }).click();
  await page.getByRole("button", { name: "This device" }).click();
  await (await chooser).setFiles(file);
}

export async function exportToDevice(page: Page): Promise<Download> {
  const download = page.waitForEvent("download");
  await page.getByRole("button", { name: "Export…" }).click();
  await page.getByRole("button", { name: "This device" }).click();
  return download;
}
