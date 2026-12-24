import { expect, test, type Page } from "@playwright/test";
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
  await expect(picture).toHaveCSS("background-color", "rgb(255, 255, 255)");
  await expectAccessible(page);

  await page.getByLabel("Colours").selectOption("Dark");
  await expect(picture).toHaveCSS("background-color", "rgb(29, 26, 22)");
  await page.getByLabel("Colours").selectOption("Paper");
  await expect(picture).toHaveCSS("background-color", "rgb(244, 239, 228)");
  await page.getByLabel("Background").uncheck();
  await expect(picture).toHaveCSS("background-color", "rgba(0, 0, 0, 0)");
  await expect(page.locator("body")).toHaveCSS(
    "background-color",
    "rgb(29, 26, 22)",
  );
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

const millimetresPerPoint = 25.4 / 72;

async function printedPages(page: Page): Promise<[number, number][]> {
  await page.getByRole("button", { name: "Save as PDF" }).click();
  await expect(page.locator("html")).toHaveAttribute("data-printed", "hartley");
  const pdf = (await page.pdf({ preferCSSPageSize: true })).toString("latin1");
  expect(pdf.match(/\/Type \/Page\b/g)).toHaveLength(
    pdf.match(/\/MediaBox/g)?.length ?? 0,
  );
  return [...pdf.matchAll(/\/MediaBox \[0 0 ([\d.]+) ([\d.]+)\]/g)].map(
    ([, width, height]) => [
      Math.round(Number(width) * millimetresPerPoint),
      Math.round(Number(height) * millimetresPerPoint),
    ],
  );
}

async function openPdfOptionsWithoutPrinting(page: Page): Promise<void> {
  await page.addInitScript(() => {
    window.print = (): void => {
      document.documentElement.dataset["printed"] = document.title;
    };
  });
  await openHartley(page);
  await openOptions(page, "PDF");
}

test("prints the whole picture on one sheet of A4, and leaves the page as it was once closed", async ({
  page,
}) => {
  await openPdfOptionsWithoutPrinting(page);

  expect(await printedPages(page)).toEqual([[297, 210]]);

  await page.keyboard.press("Escape");
  await expect(page.locator(".picture-copy")).toHaveCount(0);
  await expect(page).toHaveTitle("Ancestry");
});

test("prints again, even when the browser is late to say that it printed", async ({
  page,
}) => {
  await openPdfOptionsWithoutPrinting(page);
  await printedPages(page);
  await page.getByLabel("Paper size").selectOption("A3");
  await page.getByRole("button", { name: "Save as PDF" }).click();
  await page.evaluate(() => dispatchEvent(new Event("afterprint")));

  await expect(page.locator(".picture-page")).toHaveCount(1);
  await expect(page).toHaveTitle("hartley");
  expect(await printedPages(page)).toEqual([[420, 297]]);
});

test("every paper size prints one page, with nothing spilling onto a second", async ({
  page,
}) => {
  await openPdfOptionsWithoutPrinting(page);
  await page.getByLabel("Colours").selectOption("Dark");

  const paper = page.getByLabel("Paper size");
  for (const [size, long, short] of [
    ["A3", 420, 297],
    ["A2", 594, 420],
    ["A1", 841, 594],
    ["A0", 1189, 841],
    ["US Letter", 279, 216],
    ["US Legal", 356, 216],
    ["US Tabloid", 432, 279],
  ] as const) {
    await paper.selectOption(size);
    expect(await printedPages(page), size).toEqual([[long, short]]);
  }
});

test("splits the picture over several sheets that together show everyone", async ({
  page,
}) => {
  await openPdfOptionsWithoutPrinting(page);
  await expect(page.getByLabel("Sheets")).toBeVisible();
  // Both before the page is redrawn: neither may undo the other.
  await page.evaluate(() => {
    const choose = (label: string, option: string): void => {
      const select = [...document.querySelectorAll("dialog label")]
        .find((element) => element.firstChild?.textContent === label)
        ?.querySelector("select");
      const chosen = [...(select?.options ?? [])].find(
        ({ text }) => text === option,
      );
      if (select && chosen) {
        select.value = chosen.value;
        select.dispatchEvent(new Event("change", { bubbles: true }));
      }
    };
    choose("Sheets", "Up to 4");
    choose("Colours", "Dark");
  });
  await expect(page.getByText(/^4 sheets, A4 landscape/)).toBeVisible();
  await expect(page.locator(".picture-sheet")).toHaveClass(/theme-dark/);
  await expectAccessible(page);

  await page.getByRole("button", { name: "Save as PDF" }).click();
  const names = await page
    .locator(".picture-page")
    .evaluateAll((sheets) =>
      sheets.map((sheet) =>
        [...sheet.querySelectorAll(".card")].map((card) =>
          card.getAttribute("title"),
        ),
      ),
    );
  expect(names).toHaveLength(4);
  expect(new Set(names.flat()).size).toBe(15);
  expect(Math.max(...names.map((onSheet) => onSheet.length))).toBeLessThan(15);

  const pages = await printedPages(page);
  expect(pages).toEqual(Array(4).fill([297, 210]));
});

test("limits the picture to someone's nearest relatives", async ({ page }) => {
  await openHartley(page);
  await openOptions(page, "PDF");
  const cards = page.locator("picture-preview .card");
  await page.getByLabel("People").selectOption("Ancestors of…");
  const person = page.getByRole("combobox", { name: "Person" });
  const margaret = person.locator("option", { hasText: "Margaret" }).first();
  await person.selectOption({ label: await margaret.innerText() });
  await expect(cards).toHaveCount(7);
  await page.getByLabel("Generations away").selectOption("Up to 1");
  await expect(cards).toHaveCount(3);
  await page.getByLabel("Cards").selectOption("Names and dates only");
  await expect(cards.locator("img")).toHaveCount(0);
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
