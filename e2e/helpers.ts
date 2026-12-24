import AxeBuilder from "@axe-core/playwright";
import { expect, type Download, type Page } from "@playwright/test";
import path from "node:path";
import { inflateRawSync } from "node:zlib";

export const hartley = path.join(
  import.meta.dirname,
  "fixtures",
  "hartley.ged",
);

export interface Upload {
  name: string;
  mimeType: string;
  buffer: Buffer;
}

// Export always writes gedcom.ged first, deflated.
export function gedcomIn(archive: Buffer): string[] {
  const nameLength = archive.readUInt16LE(26);
  expect(archive.toString("utf8", 30, 30 + nameLength)).toBe("gedcom.ged");
  const contentStart = 30 + nameLength + archive.readUInt16LE(28);
  return inflateRawSync(archive.subarray(contentStart))
    .toString("utf8")
    .split("\n");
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

type Place = "This device" | "Google Drive";

async function chooseFile(
  page: Page,
  action: "Import" | "Export",
  place: Place,
): Promise<void> {
  if ((page.viewportSize()?.width ?? 0) < 768) {
    await page.getByRole("button", { name: "Menu" }).click();
    await page.getByRole("button", { name: `${action}…` }).click();
    await page.getByRole("button", { name: place }).click();
  } else {
    await page.getByRole("button", { name: "File", exact: true }).click();
    await page.getByRole("menuitem", { name: `${action} ` }).click();
    await page.getByRole("menuitem", { name: place }).click();
  }
}

export async function importFrom(page: Page, place: Place): Promise<void> {
  await chooseFile(page, "Import", place);
}

export async function exportTo(page: Page, place: Place): Promise<void> {
  await chooseFile(page, "Export", place);
}

export async function importFile(
  page: Page,
  file: string | Upload,
): Promise<void> {
  const chooser = page.waitForEvent("filechooser");
  await importFrom(page, "This device");
  await (await chooser).setFiles(file);
}

export async function exportToDevice(page: Page): Promise<Download> {
  const download = page.waitForEvent("download");
  await exportTo(page, "This device");
  return download;
}

export async function makeUnsavedChange(page: Page): Promise<void> {
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await page.getByRole("checkbox", { name: "Feature on the chart" }).check();
}

export async function openHartley(page: Page): Promise<void> {
  await page.goto("./");
  await importFile(page, hartley);
}

export async function openFilter(page: Page): Promise<void> {
  await page.getByRole("button", { name: "Filter" }).click();
}

export async function filterToAncestorsOfMargaret(page: Page): Promise<void> {
  await page
    .getByRole("combobox", { name: "People" })
    .selectOption("Ancestors of…");
  const person = page.getByRole("combobox", { name: "Person" });
  await person.click();
  await person.pressSequentially("marg");
  await expect(page.getByRole("option", { name: /^Margaret/ })).toBeInViewport({
    ratio: 1,
  });
  await person.press("Enter");
  await expect(person).toHaveValue("Margaret Okafor");
}

export async function editPerson(page: Page, name: RegExp): Promise<void> {
  await page.getByRole("button", { name }).click();
  await page.getByRole("button", { name: "Edit details" }).click();
}

export async function expectAccessible(page: Page): Promise<void> {
  const { violations } = await new AxeBuilder({ page }).analyze();
  expect(violations).toEqual([]);
}
