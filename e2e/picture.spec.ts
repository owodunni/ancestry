import { expect, test, type Locator, type Page } from "@playwright/test";
import { readFile } from "node:fs/promises";
import {
  collectErrors,
  expectAccessible,
  hartley,
  importFile,
  openHartley,
} from "./helpers.ts";

async function openOptions(page: Page, format: "PDF" | "SVG"): Promise<void> {
  await page.getByRole("button", { name: "File", exact: true }).click();
  await page.getByRole("menuitem", { name: `Save as ${format}` }).click();
}

async function savedSvg(page: Page): Promise<string> {
  const download = page.waitForEvent("download");
  await page.getByRole("button", { name: "Save as SVG" }).click();
  const file = await download;
  expect(file.suggestedFilename()).toBe("hartley.svg");
  return readFile(await file.path(), "utf8");
}

async function backgroundOf(locator: Locator): Promise<string> {
  return locator.evaluate(
    (element) => getComputedStyle(element).backgroundColor,
  );
}

test("the picture is white by default on a dark page, and takes the colours chosen", async ({
  page,
}) => {
  const errors = collectErrors(page);
  await page.emulateMedia({ colorScheme: "dark" });
  await openHartley(page);
  await openOptions(page, "PDF");

  const preview = page.getByRole("region", { name: "Preview" });
  const picture = preview.locator(".picture");
  await expect(preview.locator(".picture-sheet")).toBeInViewport({ ratio: 1 });
  await expect(picture.locator(".card")).toHaveCount(15);
  expect(await backgroundOf(picture)).toBe("rgb(255, 255, 255)");
  await expectAccessible(page);

  await page.getByLabel("Colours").selectOption("Dark");
  expect(await backgroundOf(picture)).toBe("rgb(29, 26, 22)");
  await page.getByLabel("Colours").selectOption("Paper");
  expect(await backgroundOf(picture)).toBe("rgb(244, 239, 228)");
  await page.getByLabel("Background").uncheck();
  expect(await backgroundOf(picture)).toBe("rgba(0, 0, 0, 0)");
  expect(await backgroundOf(page.locator("body"))).toBe("rgb(29, 26, 22)");
  expect(errors).toEqual([]);
});

test("saves an SVG that needs nothing but itself, looking as chosen", async ({
  page,
}) => {
  const long = "Ship’s carpenter and builder of very small boats in bottles";
  const gedcom = (await readFile(hartley, "utf8")).replace(
    /OCCU Ship.s carpenter/,
    `OCCU ${long}`,
  );
  expect(gedcom).toContain(long);
  await page.goto("./");
  await importFile(page, {
    name: "hartley.ged",
    mimeType: "text/plain",
    buffer: Buffer.from(gedcom),
  });
  await openOptions(page, "SVG");
  await page.getByLabel("Colours").selectOption("Dark");
  const dark = await savedSvg(page);
  await page.getByLabel("Background").uncheck();
  const seeThrough = await savedSvg(page);

  expect(dark).toContain('fill="rgb(29, 26, 22)"');
  expect(dark).toContain("born c. 1860");
  expect(seeThrough).not.toContain('fill="rgb(29, 26, 22)"');
  expect(seeThrough).not.toContain("born c. 1860");
  expect(dark).not.toContain("foreignObject");
  expect(dark).not.toContain(long);
  expect(dark).toMatch(/>Ship’s carpenter and [^<]*<\/text><text[^>]*>…</);
  expect(dark).toMatch(/@font-face \{[^}]*EB Garamond[^}]*url\("data:font/);
  expect(dark).not.toMatch(/(href="|url\(")(?!data:)/);

  await page.setContent(dark);
  await expect(page.getByText("Margaret", { exact: true })).toBeVisible();
  await expect(page.locator("image").first()).toBeVisible();
});

test("saves a PDF of the whole picture on one page of its own size, then leaves the page as it was", async ({
  page,
}) => {
  await page.addInitScript(() => {
    window.print = (): void => {
      document.documentElement.dataset["printed"] = document.title;
    };
  });
  await openHartley(page);
  await openOptions(page, "PDF");
  const picture = page.locator("picture-preview .picture");
  const { width, height } = await picture.evaluate((element: HTMLElement) => ({
    width: element.offsetWidth,
    height: element.offsetHeight,
  }));

  await page.getByRole("button", { name: "Save as PDF" }).click();
  await expect(page.locator("html")).toHaveAttribute("data-printed", "hartley");
  const pdf = (await page.pdf({ preferCSSPageSize: true })).toString("latin1");

  expect(pdf.match(/\/Type \/Page\b/g)).toHaveLength(1);
  const [, points = ""] = /\/MediaBox \[0 0 ([^\]]+)\]/.exec(pdf) ?? [];
  const [pageWidth = 0, pageHeight = 0] = points
    .split(" ")
    .map((side) => (Number(side) * 96) / 72);
  expect(Math.abs(pageWidth - width)).toBeLessThan(2);
  expect(Math.abs(pageHeight - height)).toBeLessThan(2);

  await expect(page.locator(".picture-copy")).toHaveCount(0);
  await expect(page).toHaveTitle("Ancestry");
  await expect(page.getByRole("dialog", { name: "Save as PDF" })).toBeVisible();
});

test("on a phone the options open as a sheet, with the preview and the button in view", async ({
  page,
}) => {
  await page.setViewportSize({ width: 390, height: 667 });
  await openHartley(page);
  await page.getByRole("button", { name: "Menu" }).click();
  await page.getByRole("button", { name: "Save as PDF…" }).click();
  const sheet = page.getByRole("dialog", { name: "Save as PDF" });
  await expect(sheet.locator(".picture-sheet")).toBeInViewport({ ratio: 1 });
  await expect(
    sheet.getByRole("button", { name: "Save as PDF" }),
  ).toBeInViewport({ ratio: 1 });
  await expectAccessible(page);
});
