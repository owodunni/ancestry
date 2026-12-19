import AxeBuilder from "@axe-core/playwright";
import { expect, test, type Page } from "@playwright/test";
import { readFile } from "node:fs/promises";
import path from "node:path";

const hartley = path.join(import.meta.dirname, "fixtures", "hartley.json");

function collectErrors(page: Page): string[] {
  const errors: string[] = [];
  page.on("pageerror", (error) => errors.push(error.message));
  page.on("console", (message) => {
    if (message.type() === "error" || message.type() === "warning") {
      errors.push(`${message.type()}: ${message.text()}`);
    }
  });
  return errors;
}

/** Waits for the page to draw this many frames, for zooming to scroll. */
async function afterFrames(page: Page, frames: number): Promise<void> {
  await page.evaluate(async (count) => {
    for (let i = 0; i < count; i++) {
      await new Promise((resolve) => requestAnimationFrame(resolve));
    }
  }, frames);
}

async function importFile(
  page: Page,
  file: string | { name: string; mimeType: string; buffer: Buffer },
): Promise<void> {
  const chooser = page.waitForEvent("filechooser");
  await page.getByRole("button", { name: "Import…" }).click();
  await (await chooser).setFiles(file);
}

test("starts with nothing open and nothing to export", async ({ page }) => {
  const errors = collectErrors(page);

  await page.goto("./");

  await expect(page).toHaveTitle("Ancestry");
  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "No family tree open",
  );
  await expect(page.locator(".card")).toHaveCount(0);
  await expect(page.getByRole("button", { name: "Export" })).toBeDisabled();
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);
  expect(errors).toEqual([]);
});

test("imports a family from a file without errors or accessibility problems", async ({
  page,
}) => {
  const errors = collectErrors(page);

  await page.goto("./");
  await importFile(page, hartley);

  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "The Hartley family",
  );
  await expect(page.locator(".card")).toHaveCount(15);
  await expect(page.locator("svg.connectors path")).toHaveCount(14);
  await page.getByRole("button", { name: /^William Hartley/ }).click();
  await expect(
    page.getByRole("heading", { level: 2, name: "William Hartley" }),
  ).toBeVisible();
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);
  expect(errors).toEqual([]);
});

test("selecting someone and featuring them gives them a full card", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  const rose = page.getByRole("button", { name: /^Rose Hartley/ });
  await expect(rose).toHaveClass(/card--sparse/);

  await rose.click();
  await expect(
    page.getByRole("heading", { level: 2, name: "Rose Hartley" }),
  ).toBeVisible();
  await page.getByRole("checkbox", { name: "Feature on the chart" }).check();

  await expect(rose).toHaveClass(/card--featured/);
  await expect(rose).toContainText("(featured)");
});

test("clicking the open person again closes the panel", async ({ page }) => {
  await page.goto("./");
  await importFile(page, hartley);
  const william = page.getByRole("button", { name: /^William Hartley/ });
  const panel = page.getByRole("complementary", { name: "Selected person" });
  await expect(panel).toBeHidden();

  await william.click();
  await expect(panel).toBeVisible();
  await expect(panel).not.toContainText("What we know");
  await expect(panel).not.toContainText("Photo");

  await william.click();
  await expect(panel).toBeHidden();
  await expect(william).toHaveAttribute("aria-pressed", "false");
});

test("exports the tree, with changes, to a file of the same name", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await page.getByRole("checkbox", { name: "Feature on the chart" }).check();

  const download = page.waitForEvent("download");
  await page.getByRole("button", { name: "Export" }).click();
  const saved = await download;

  expect(saved.suggestedFilename()).toBe("hartley.json");
  const original = JSON.parse(await readFile(hartley, "utf8")) as {
    people: { id: string; featured: boolean }[];
  };
  const expected = {
    ...original,
    people: original.people.map((person) =>
      person.id === "rose" ? { ...person, featured: true } : person,
    ),
  };
  expect(JSON.parse(await readFile(await saved.path(), "utf8"))).toEqual(
    expected,
  );
});

test("imports a family from a file dropped on the page", async ({ page }) => {
  await page.goto("./");
  const text = await readFile(hartley, "utf8");
  const dataTransfer = await page.evaluateHandle((json) => {
    const transfer = new DataTransfer();
    transfer.items.add(
      new File([json], "hartley.json", { type: "application/json" }),
    );
    return transfer;
  }, text);

  await page.locator("main").dispatchEvent("dragover", { dataTransfer });
  await page.locator("main").dispatchEvent("drop", { dataTransfer });

  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "The Hartley family",
  );
  await expect(page.locator(".card")).toHaveCount(15);
});

test("a file that is not a tree says why", async ({ page }) => {
  await page.goto("./");
  await importFile(page, {
    name: "notes.txt",
    mimeType: "text/plain",
    buffer: Buffer.from("hello"),
  });

  await expect(page.getByRole("alert")).toHaveText(
    "notes.txt: This is not a family tree file.",
  );
  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "No family tree open",
  );
});

test("the theme switches to dark colours", async ({ page }) => {
  await page.emulateMedia({ colorScheme: "dark" });
  await page.goto("./");
  await importFile(page, hartley);
  const background = await page
    .locator("body")
    .evaluate((body) => getComputedStyle(body).backgroundColor);
  expect(background).toBe("rgb(29, 26, 22)");
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);
});

test("imports a GEDCOM file and exports it as our own JSON", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, {
    name: "trad.ged",
    mimeType: "application/octet-stream",
    // ANSEL: the byte 0xE8 puts an umlaut on the letter after it.
    buffer: Buffer.from(
      "0 HEAD\r\n1 CHAR ANSEL\r\n1 FILE trad.ged\r\n0 @1@ INDI\r\n1 NAME Nils /Str\xe8om/\r\n0 TRLR\r\n",
      "latin1",
    ),
  });

  await expect(page.getByRole("heading", { level: 1 })).toHaveText("trad");
  await expect(page.getByRole("button", { name: /^Nils Ström/ })).toBeVisible();

  const download = page.waitForEvent("download");
  await page.getByRole("button", { name: "Export" }).click();
  const saved = await download;

  expect(saved.suggestedFilename()).toBe("trad.json");
  const exported = JSON.parse(await readFile(await saved.path(), "utf8")) as {
    format: string;
    people: { surname: string }[];
  };
  expect(exported.format).toBe("ancestry");
  expect(exported.people.map((person) => person.surname)).toEqual(["Ström"]);
});

test("zooming out shows less on each card, down to the shape of the family", async ({
  page,
}) => {
  const errors = collectErrors(page);
  await page.goto("./");
  await importFile(page, hartley);
  const chart = page.locator(".chart");
  const zoomOut = page.getByRole("button", { name: "Zoom out" });
  await page.getByRole("button", { name: "Zoom in" }).click();
  await expect(chart).toHaveClass(/chart--close/);
  await expect(page.getByText("Wool comber")).toBeVisible();

  while (
    !((await chart.getAttribute("class")) ?? "").includes("chart--names")
  ) {
    await zoomOut.click();
  }
  await expect(page.getByText("Wool comber")).toBeHidden();

  while (
    !((await chart.getAttribute("class")) ?? "").includes("chart--shape")
  ) {
    await zoomOut.click();
  }
  await page.getByRole("button", { name: /^Thomas Hartley/ }).click();
  await expect(
    page.getByRole("heading", { level: 2, name: "Thomas Hartley" }),
  ).toBeVisible();

  await page.getByRole("button", { name: "Fit" }).click();
  await expect(chart).not.toHaveClass(/chart--shape/);
  expect(errors).toEqual([]);
});

test("pinching zooms around the pointer", async ({ page }) => {
  await page.goto("./");
  await importFile(page, hartley);
  // Zoomed in far enough that the chart scrolls, with Albert in the middle.
  const zoomIn = page.getByRole("button", { name: "Zoom in" });
  await zoomIn.click();
  await zoomIn.click();
  await afterFrames(page, 5);
  const albert = page.getByRole("button", { name: /^Albert Hartley/ });
  await albert.evaluate((card) => {
    card.scrollIntoView({ block: "center", inline: "center" });
  });
  const zoomBefore = await page.locator("output").textContent();
  const box = await albert.boundingBox();
  expect(box).not.toBeNull();
  const before = box ?? { x: 0, y: 0, width: 1, height: 1 };
  await page.mouse.move(before.x + 10, before.y + 10);

  await page.keyboard.down("Control");
  await page.mouse.wheel(0, -40);
  await page.keyboard.up("Control");

  await expect(page.locator("output")).not.toHaveText(zoomBefore ?? "");
  // The point under the pointer stays under it: Albert's card grows by the
  // zoom, around that point.
  await expect
    .poll(async () => {
      const after = await albert.boundingBox();
      if (after === null) return Infinity;
      const zoom = after.width / before.width;
      return Math.hypot(
        after.x + 10 * zoom - (before.x + 10),
        after.y + 10 * zoom - (before.y + 10),
      );
    })
    .toBeLessThan(2);
});
