import AxeBuilder from "@axe-core/playwright";
import { expect, test, type Locator, type Page } from "@playwright/test";
import { execFileSync } from "node:child_process";
import { readFile } from "node:fs/promises";
import {
  collectErrors,
  exportToDevice,
  hartley,
  importFile,
  importFrom,
  makeUnsavedChange,
  gedcomIn,
  type Upload,
} from "./helpers.ts";

async function screenBoxOf(
  locator: Locator,
): Promise<{ x: number; y: number; width: number; height: number }> {
  const box = await locator.boundingBox();
  expect(box).not.toBeNull();
  return box ?? { x: 0, y: 0, width: 0, height: 0 };
}

/** Whether leaving the page now would ask first. */
async function warnsBeforeLeaving(page: Page): Promise<boolean> {
  return page.evaluate(() => {
    const leaving = new Event("beforeunload", { cancelable: true });
    dispatchEvent(leaving);
    return leaving.defaultPrevented;
  });
}

test("starts with an outlined card in place of a tree, and nothing to export", async ({
  page,
}) => {
  const errors = collectErrors(page);

  await page.goto("./");

  await expect(page).toHaveTitle("Ancestry");
  await expect(page.getByRole("heading", { level: 1 })).toHaveText("Ancestry");
  await expect(
    page.getByRole("button", { name: "John Doe: start a new tree" }),
  ).toBeVisible();
  await expect(page.getByText("+ Start a new tree")).toBeVisible();
  await expect(page.locator(".card")).toHaveCount(0);
  await page.getByRole("button", { name: "File", exact: true }).click();
  await expect(
    page.getByRole("menuitem", { name: "Export to" }),
  ).toBeDisabled();
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);
  expect(errors).toEqual([]);
});

test("the import picker offers GEDCOM files, alone or with photos", async ({
  page,
}) => {
  await page.goto("./");
  const chooser = page.waitForEvent("filechooser");
  await importFrom(page, "This device");
  const accepted = await (await chooser).element().getAttribute("accept");
  expect(accepted?.split(",")).toEqual([".ged", ".gdz", ".gedzip"]);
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
  await expect(page.locator("svg.connectors path")).toHaveCount(9);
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

test("featuring someone can be undone and redone from the keyboard", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  const rose = page.getByRole("button", { name: /^Rose Hartley/ });
  await rose.click();
  await page.getByRole("checkbox", { name: "Feature on the chart" }).check();
  await expect(rose).toHaveClass(/card--featured/);

  await page.keyboard.press("ControlOrMeta+z");
  await expect(rose).not.toHaveClass(/card--featured/);
  await expect(page.getByRole("button", { name: "Undo" })).toBeDisabled();

  await page.keyboard.press("ControlOrMeta+Shift+z");
  await expect(rose).toHaveClass(/card--featured/);
  await expect(page.getByRole("button", { name: "Redo" })).toBeDisabled();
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

test("selecting someone highlights their line, and focus shows only it", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  const margaret = page.getByRole("button", { name: /^Margaret Okafor/ });
  const rose = page.getByRole("button", { name: /^Rose Hartley/ });

  await margaret.click();
  await expect(rose).toHaveClass(/is-faded/);
  await expect(margaret).not.toHaveClass(/is-faded/);

  await page
    .getByRole("group", { name: "Show only" })
    .getByRole("button", { name: "Ancestors" })
    .click();
  await expect(page.getByText("Margaret Okafor’s ancestors")).toBeVisible();
  await expect(rose).toBeHidden();
  await expect(page.locator(".card")).toHaveCount(7);

  await page.getByRole("button", { name: "Show whole tree" }).click();
  await expect(page.locator(".card")).toHaveCount(15);
  await expect(page.getByText("Margaret Okafor’s ancestors")).toBeHidden();
});

test("a minus on a line hides that branch, and a plus shows it again, with the couple staying put", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  const margaret = page.getByRole("button", { name: /^Margaret Okafor/ });
  const lily = page.getByRole("button", { name: /^Lily Chen/ });
  const before = await screenBoxOf(margaret);

  await page
    .getByRole("button", { name: "Hide descendants of Margaret and Raymond" })
    .click();
  await expect(lily).toBeHidden();
  await expect(page.locator(".card")).toHaveCount(11);
  await expect(page.getByText("4 hidden")).toBeVisible();
  const after = await screenBoxOf(margaret);
  expect(after.x).toBeCloseTo(before.x, 1);
  expect(after.y).toBeCloseTo(before.y, 1);
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);

  await page
    .getByRole("button", { name: "Show descendants of Margaret and Raymond" })
    .click();
  await expect(lily).toBeVisible();
  await expect(page.locator(".card")).toHaveCount(15);
});

test("exports the tree, with its changes, to a file of the same name that opens again", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  await makeUnsavedChange(page);

  const saved = await exportToDevice(page);

  expect(saved.suggestedFilename()).toBe("hartley.gdz");
  const archive = await readFile(await saved.path());
  const gedcom = gedcomIn(archive);
  expect(gedcom).toContain("2 VERS 7.0");
  const rose = gedcom.slice(gedcom.indexOf("0 @ROSE@ INDI") + 1);
  expect(
    rose.slice(
      0,
      rose.findIndex((line) => line.startsWith("0")),
    ),
  ).toEqual(expect.arrayContaining(["1 NAME Rose /Hartley/", "1 _FEATURED Y"]));

  await importFile(page, {
    name: "copy.gdz",
    mimeType: "application/octet-stream",
    buffer: archive,
  });
  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "The Hartley family",
  );
  await expect(page.locator(".card")).toHaveCount(15);
  await expect(
    page.getByRole("button", { name: /^Rose Hartley/ }),
  ).toContainText("(featured)");
});

test("imports a family from a file dropped on the page", async ({ page }) => {
  await page.goto("./");
  const text = await readFile(hartley, "utf8");
  const dataTransfer = await page.evaluateHandle((gedcom) => {
    const transfer = new DataTransfer();
    transfer.items.add(
      new File([gedcom], "hartley.ged", { type: "text/plain" }),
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
    "notes.txt: This is not a GEDCOM file: it does not start with a header.",
  );
  await expect(page.getByRole("heading", { level: 1 })).toHaveText("Ancestry");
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

test("imports a GEDCOM file and exports it as a .gdz file", async ({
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

  const saved = await exportToDevice(page);

  expect(saved.suggestedFilename()).toBe("trad.gdz");
  expect(gedcomIn(await readFile(await saved.path()))).toContain(
    "1 NAME Nils /Ström/",
  );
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

test("pinching zooms around the pointer, and the cards sharpen once it stops", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  const chart = page.locator(".chart");
  const albert = page.getByRole("button", { name: /^Albert Hartley/ });
  const zoomBefore = await page.locator("output").textContent();
  const before = await screenBoxOf(albert);
  await page.mouse.move(before.x + 10, before.y + 10);

  await page.keyboard.down("Control");
  await page.mouse.wheel(0, 40);
  await page.keyboard.up("Control");

  await expect(page.locator("output")).not.toHaveText(zoomBefore ?? "");
  const after = await screenBoxOf(albert);
  const zoom = after.width / before.width;
  const pointUnderPointerDrift = Math.hypot(
    after.x + 10 * zoom - (before.x + 10),
    after.y + 10 * zoom - (before.y + 10),
  );
  expect(zoom).toBeLessThan(1);
  expect(pointUnderPointerDrift).toBeLessThan(2);
  await expect(chart).not.toHaveClass(/is-moving/);
});

test("dragging pans the chart without selecting the card it started on", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  const albert = page.getByRole("button", { name: /^Albert Hartley/ });
  const before = await screenBoxOf(albert);

  await page.mouse.move(before.x + 20, before.y + 20);
  await page.mouse.down();
  await page.mouse.move(before.x + 70, before.y + 50, { steps: 5 });
  await page.mouse.move(before.x + 100, before.y + 20, { steps: 5 });
  await page.mouse.up();

  const after = await screenBoxOf(albert);
  expect(after.x - before.x).toBeCloseTo(80, 0);
  expect(after.y - before.y).toBeCloseTo(0, 0);
  await expect(
    page.getByRole("complementary", { name: "Selected person" }),
  ).toBeHidden();

  await albert.click();
  await expect(
    page.getByRole("heading", { level: 2, name: "Albert Hartley" }),
  ).toBeVisible();
});

test("the wheel pans the chart", async ({ page }) => {
  await page.goto("./");
  await importFile(page, hartley);
  const albert = page.getByRole("button", { name: /^Albert Hartley/ });
  const before = await screenBoxOf(albert);
  await page.mouse.move(before.x + 10, before.y + 10);

  await page.mouse.wheel(30, 60);

  await expect
    .poll(async () => {
      const after = await screenBoxOf(albert);
      return [after.x - before.x, after.y - before.y].map(Math.round);
    })
    .toEqual([-30, -60]);
});

test("the page names the commit it was built from", async ({ page }) => {
  const commit = execFileSync("git", ["rev-parse", "HEAD"], {
    encoding: "utf8",
  }).trim();
  await page.goto("./");
  await expect(page.locator('meta[name="commit"]')).toHaveAttribute(
    "content",
    commit,
  );
});

test("edits a person's details in the panel, without accessibility problems", async ({
  page,
}) => {
  const errors = collectErrors(page);
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await page.getByRole("button", { name: "Edit details" }).click();

  const given = page.getByRole("textbox", { name: "Given names" });
  await expect(given).toBeFocused();
  await given.fill("Rosie May");
  await page.getByRole("textbox", { name: "Occupation" }).fill("Milliner");
  await page.getByRole("textbox", { name: "Occupation" }).press("Tab");

  await expect(
    page.getByRole("button", { name: /^Rosie May Hartley/ }),
  ).toBeVisible();
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);

  await page.getByRole("button", { name: "Done" }).click();
  const panel = page.getByRole("complementary", { name: "Selected person" });
  await expect(
    panel.getByRole("heading", { level: 2, name: "Rosie May Hartley" }),
  ).toBeVisible();
  await expect(panel).toContainText("Milliner");

  await page.getByRole("button", { name: "Undo" }).click();
  await expect(panel).not.toContainText("Milliner");
  expect(errors).toEqual([]);
});

test("adds a relative from the panel, and deletes them again", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await page.getByRole("button", { name: "Edit details" }).click();

  await page
    .getByRole("group", { name: "Add a relative" })
    .getByRole("button", { name: "Child" })
    .click();
  await expect(page.locator(".card")).toHaveCount(16);
  await page.getByRole("textbox", { name: "Given names" }).fill("Ada");
  await page.getByRole("textbox", { name: "Given names" }).press("Enter");
  await expect(
    page.getByRole("button", { name: /^Ada Hartley/ }),
  ).toBeVisible();
  // A child of one parent hangs by one line.
  await expect(page.locator("svg.connectors path")).toHaveCount(9 + 1);

  await page.getByRole("button", { name: "Delete Ada Hartley" }).click();
  await expect(page.locator(".card")).toHaveCount(15);
  await expect(page.locator("svg.connectors path")).toHaveCount(9);
});

test("adds a half sibling who shares only one parent", async ({ page }) => {
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await page.getByRole("button", { name: "Edit details" }).click();

  await page
    .getByRole("group", { name: "Add a relative" })
    .getByRole("button", { name: "Half sibling through Thomas Hartley" })
    .click();
  await expect(page.locator(".card")).toHaveCount(16);
  await page.getByRole("textbox", { name: "Given names" }).fill("Ada");
  await page.getByRole("textbox", { name: "Given names" }).press("Enter");

  await expect(
    page.getByRole("button", { name: /^Ada Hartley/ }),
  ).toBeVisible();
  // Hangs from Thomas alone, by one line.
  await expect(page.locator("svg.connectors path")).toHaveCount(9 + 1);
});

test("unlinks a child from their parents", async ({ page }) => {
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await page.getByRole("button", { name: "Edit details" }).click();

  await page
    .getByRole("button", { name: "Remove Rose Hartley from their parents" })
    .click();

  await expect(page.locator(".card")).toHaveCount(15);
  await expect(page.locator("svg.connectors path")).toHaveCount(8);
});

test("reloading the page keeps the tree and its unsaved changes", async ({
  page,
}) => {
  const errors = collectErrors(page);
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await page.getByRole("button", { name: "Edit details" }).click();
  await page.getByRole("textbox", { name: "Given names" }).fill("Rosie May");
  await page.getByRole("textbox", { name: "Given names" }).press("Enter");
  await expect(
    page.getByRole("button", { name: /^Rosie May Hartley/ }),
  ).toBeVisible();

  await page.reload();

  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "The Hartley family",
  );
  await expect(page.locator(".card")).toHaveCount(15);
  await expect(
    page.getByRole("button", { name: /^Rosie May Hartley/ }),
  ).toBeVisible();
  await expect.poll(() => warnsBeforeLeaving(page)).toBe(true);

  const saved = await exportToDevice(page);
  expect(saved.suggestedFilename()).toBe("hartley.gdz");
  expect(errors).toEqual([]);
});

test("each tab keeps its own tree across reloads", async ({
  page,
  context,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  await expect(page.locator(".card")).toHaveCount(15);

  const other = await context.newPage();
  await other.goto("./");
  await other
    .getByRole("button", { name: "John Doe: start a new tree" })
    .click();
  await expect(other.locator(".card")).toHaveCount(1);

  await page.reload();
  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "The Hartley family",
  );
  await expect(page.locator(".card")).toHaveCount(15);
  await other.reload();
  await expect(other.getByRole("heading", { level: 1 })).toHaveText(
    "Our family",
  );
});

test("a stored tree that cannot be opened is kept to download until a new tree replaces it", async ({
  page,
}) => {
  const errors = collectErrors(page);
  const damaged = '{"version":1,"name":"hartley.ged"';
  await page.goto("./");
  await page.evaluate((text) => {
    sessionStorage.setItem("ancestry-session", text);
  }, damaged);
  await page.reload();
  // Opening it must not overwrite it, so it is still there to offer.
  await page.reload();

  const alert = page.getByRole("alert");
  await expect(alert).toContainText(
    "The tree this tab had open could not be opened.",
  );
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);
  const download = page.waitForEvent("download");
  await alert.getByRole("button", { name: "Download" }).click();
  expect(await readFile(await (await download).path(), "utf8")).toBe(damaged);

  await page
    .getByRole("button", { name: "John Doe: start a new tree" })
    .click();
  await expect(alert).toHaveCount(0);
  await page.reload();
  await expect(page.locator(".card")).toHaveCount(1);
  await expect(page.getByRole("alert")).toHaveCount(0);
  expect(errors).toEqual([]);
});

test("warns before leaving with unsaved changes", async ({ page }) => {
  await page.goto("./");
  await importFile(page, hartley);
  await makeUnsavedChange(page);
  await expect.poll(() => warnsBeforeLeaving(page)).toBe(true);

  const warning = page.waitForEvent("dialog");
  await page.close({ runBeforeUnload: true });
  const dialog = await warning;
  expect(dialog.type()).toBe("beforeunload");
  await dialog.dismiss();
});

test("stops warning once the changes are exported", async ({ page }) => {
  await page.goto("./");
  await importFile(page, hartley);
  expect(await warnsBeforeLeaving(page)).toBe(false);
  await makeUnsavedChange(page);
  await expect.poll(() => warnsBeforeLeaving(page)).toBe(true);

  await exportToDevice(page);

  await expect.poll(() => warnsBeforeLeaving(page)).toBe(false);
});

test("links two people already in the tree, and says when it cannot", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await page.getByRole("button", { name: "Edit details" }).click();
  const linking = page.getByRole("group", {
    name: "Link someone already in the tree",
  });
  const relative = linking.getByRole("combobox", { name: "As their" });
  const person = linking.getByRole("combobox", { name: "Person" });
  const suggestions = linking.getByRole("listbox", {
    name: "People with that name",
  });

  await relative.selectOption("Spouse");
  await person.fill("tho");
  await page
    .getByRole("option", { name: "Thomas Hartley (1862 – 1931)" })
    .click();
  await expect(person).toHaveValue("Thomas Hartley");
  await linking.getByRole("button", { name: "Link" }).click();
  await expect(page.getByRole("alert")).toHaveText(
    "That would make someone their own ancestor, or marry them into their own line.",
  );
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);

  await page
    .getByRole("button", { name: "Remove Rose Hartley from their parents" })
    .click();
  await expect(page.locator("svg.connectors path")).toHaveCount(8);

  await relative.selectOption("Sibling");
  await person.fill("hartley");
  await expect(suggestions.getByRole("option")).toHaveCount(7);
  await person.pressSequentially(" alb");
  await expect(suggestions.getByRole("option")).toHaveCount(1);
  await person.press("Enter");
  await expect(person).toHaveValue("Albert Hartley");
  await linking.getByRole("button", { name: "Link" }).click();
  await expect(page.locator("svg.connectors path")).toHaveCount(9);
  await expect(page.getByRole("alert")).toBeHidden();
});

test("Ctrl+Z in a field undoes the typing, not the last change to the tree, and a count that is not a number is not taken", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await page.getByRole("button", { name: "Edit details" }).click();
  await page.getByRole("textbox", { name: "Given names" }).fill("Rosie");
  await page.getByRole("textbox", { name: "Given names" }).press("Tab");
  const rosie = page.getByRole("button", { name: /^Rosie Hartley/ });
  await expect(rosie).toBeVisible();

  const occupation = page.getByRole("textbox", { name: "Occupation" });
  await occupation.pressSequentially("Mill");
  await occupation.press("ControlOrMeta+z");
  await expect(rosie).toBeVisible();

  const sources = page.getByRole("textbox", { name: "Sources" });
  await sources.fill("1 or 2");
  await sources.press("Tab");
  await expect(sources).toHaveValue("1");
});

test("starts a new tree with its first person, and grows it from there", async ({
  page,
}) => {
  const errors = collectErrors(page);
  await page.goto("./");
  await page
    .getByRole("button", { name: "John Doe: start a new tree" })
    .click();

  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "Our family",
  );
  await expect(page.locator(".card")).toHaveCount(1);
  const given = page.getByRole("textbox", { name: "Given names" });
  await expect(given).toBeFocused();
  await given.fill("Ada");
  await page
    .getByRole("textbox", { name: "Surname", exact: true })
    .fill("Moss");
  await page
    .getByRole("textbox", { name: "Surname", exact: true })
    .press("Tab");
  await expect(page.getByRole("button", { name: /^Ada Moss/ })).toBeVisible();

  await page
    .getByRole("group", { name: "Add a relative" })
    .getByRole("button", { name: "Parent" })
    .click();
  await expect(page.locator(".card")).toHaveCount(2);
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);

  const saved = await exportToDevice(page);
  expect(saved.suggestedFilename()).toBe("family-tree.gdz");
  expect(errors).toEqual([]);
});

test("adds someone with no relatives yet to an open tree", async ({ page }) => {
  await page.goto("./");
  await importFile(page, hartley);

  await page.getByRole("button", { name: "Add person" }).click();

  await expect(page.locator(".card")).toHaveCount(16);
  await expect(
    page.getByRole("textbox", { name: "Given names" }),
  ).toBeFocused();
});

async function pull(page: Page, handle: Locator, by: number): Promise<void> {
  const box = await screenBoxOf(handle);
  const x = box.x + box.width / 2;
  const y = box.y + box.height / 2;
  await page.mouse.move(x, y);
  await page.mouse.down();
  await page.mouse.move(x, y + by, { steps: 10 });
  await page.mouse.up();
}

test("on a phone someone's name peeks up from the bottom, pulls up to their details, and their editor fills the screen", async ({
  page,
}) => {
  const phone = { width: 390, height: 667 };
  await page.setViewportSize(phone);
  await page.goto("./");
  await importFile(page, hartley);
  const zoom = page.getByRole("group", { name: "Zoom" });
  await expect(zoom).toBeVisible();
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();

  const sheet = page.getByRole("complementary", { name: "Selected person" });
  const edit = page.getByRole("button", { name: "Edit details" });
  const top = async (): Promise<number> => (await screenBoxOf(sheet)).y;
  await expect(
    sheet.getByRole("heading", { name: "Rose Hartley" }),
  ).toBeInViewport({ ratio: 1 });
  await expect.poll(top).toBeCloseTo(phone.height - 80);
  await expect(edit).toBeHidden();
  const toolbar = await screenBoxOf(page.locator("#chart-toolbar"));
  expect(toolbar.y + toolbar.height).toBeLessThan(phone.height - 80);
  expect(
    await page.evaluate(() => document.scrollingElement?.scrollHeight),
  ).toBe(phone.height);

  const name = sheet.getByRole("heading", { name: "Rose Hartley" });
  await pull(page, name, -150);
  await expect(edit).toBeVisible();
  await expect
    .poll(async () => {
      const box = await screenBoxOf(sheet);
      return Math.round(box.y + box.height);
    })
    .toBe(phone.height);
  const details = await screenBoxOf(sheet);
  expect(details.height).toBeLessThanOrEqual(phone.height * 0.8);
  await expect(zoom).toBeHidden();
  await page.mouse.move(195, details.y + details.height / 2);
  await page.mouse.wheel(0, 400);
  const contents = sheet.locator("> div").last();
  await expect
    .poll(() => contents.evaluate((element) => element.scrollTop))
    .toBeGreaterThan(0);

  await edit.click();
  await expect
    .poll(() => sheet.boundingBox())
    .toEqual({ x: 0, y: 0, width: 390, height: phone.height });
  expect(await page.evaluate(() => scrollY)).toBe(0);
  await expect(zoom).toBeHidden();
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);

  const handle = sheet.getByRole("button", { name: "Hide details" });
  await pull(page, handle, 30);
  await expect(sheet).toHaveCSS("transform", "none");
  await expect(handle).toBeVisible();

  await pull(page, handle, 150);
  await expect.poll(top).toBeCloseTo(phone.height - 80);
  await expect(zoom).toBeVisible();
  const peekingAccessibility = await new AxeBuilder({ page }).analyze();
  expect(peekingAccessibility.violations).toEqual([]);

  await pull(page, name, 50);
  await expect(sheet).toBeHidden();
});

test("on a phone the sheet's handle answers the keyboard after a swipe that ended without a click", async ({
  page,
}) => {
  await page.setViewportSize({ width: 390, height: 667 });
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  const sheet = page.getByRole("complementary", { name: "Selected person" });
  const showDetails = sheet.getByRole("button", { name: "Show details" });

  for (const [event, clientY] of [
    ["pointerdown", 600],
    ["pointermove", 580],
    ["pointerup", 580],
  ] as const) {
    await showDetails.dispatchEvent(event, { clientY });
  }
  await showDetails.press("Enter");
  await expect(
    sheet.getByRole("button", { name: "Edit details" }),
  ).toBeVisible();
});

test("on a phone the header is one row, with a menu that opens as a sheet from the bottom, and editing in the chart's toolbar", async ({
  page,
}) => {
  const phone = { width: 390, height: 667 };
  await page.setViewportSize(phone);
  await page.emulateMedia({ reducedMotion: "reduce" });
  await page.goto("./");
  const menu = page.getByRole("button", { name: "Menu" });
  const importButton = page.getByRole("button", { name: "Import…" });
  await expect(importButton).toBeHidden();

  await importFile(page, hartley);
  await expect(page.getByRole("dialog")).toBeHidden();
  const banner = page.getByRole("banner");
  expect((await screenBoxOf(banner)).height).toBeLessThanOrEqual(70);

  const toolbar = page.locator("#chart-toolbar");
  for (const name of ["Add person", "Undo", "Redo", "Zoom in", "Fit"]) {
    await expect(toolbar.getByRole("button", { name })).toBeInViewport({
      ratio: 1,
    });
  }

  await menu.click();
  const sheet = page.getByRole("dialog", { name: "File" });
  await expect(sheet.getByRole("button", { name: "Export…" })).toBeVisible();
  const box = await screenBoxOf(sheet);
  expect(box).toMatchObject({ x: 0, width: phone.width });
  expect(box.y + box.height).toBeCloseTo(phone.height);
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);

  await page.mouse.click(100, 200);
  await expect(sheet).toBeHidden();
  await expect(
    page.getByRole("complementary", { name: "Selected person" }),
  ).toBeHidden();

  await menu.click();
  const handle = await screenBoxOf(
    sheet.getByRole("button", { name: "Close" }),
  );
  await page.mouse.move(handle.x + handle.width / 2, handle.y + 10);
  await page.mouse.down();
  await page.mouse.move(handle.x + handle.width / 2, handle.y + 150, {
    steps: 10,
  });
  await page.mouse.up();
  await expect(sheet).toBeHidden();
});

test("on a wide screen a File menu drops down, with the places to import from beside it", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  expect(
    (await screenBoxOf(page.getByRole("banner"))).height,
  ).toBeLessThanOrEqual(70);
  const file = page.getByRole("button", { name: "File", exact: true });
  const importItem = page.getByRole("menuitem", { name: "Import from" });
  const thisDevice = page.getByRole("menuitem", { name: "This device" });

  await file.click();
  await importItem.hover();
  await expect(thisDevice).toBeInViewport({ ratio: 1 });
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);
  await thisDevice.hover();
  await expect(thisDevice).toBeFocused();
  await page.mouse.click(900, 500);
  await expect(importItem).toBeHidden();

  await file.press("Enter");
  await expect(page.getByRole("menuitem", { name: "New tree" })).toBeFocused();
  await page.keyboard.press("ArrowDown");
  await expect(importItem).toBeFocused();
  await page.keyboard.press("ArrowRight");
  await expect(thisDevice).toBeFocused();
  await page.keyboard.press("Escape");
  await expect(importItem).toBeFocused();
  await page.keyboard.press("Escape");
  await expect(file).toBeFocused();
  await expect(importItem).toBeHidden();
});

test("a new tree from the File menu asks before unsaved changes are lost", async ({
  page,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  await makeUnsavedChange(page);
  const newTree = async (): Promise<void> => {
    await page.getByRole("button", { name: "File", exact: true }).click();
    await page.getByRole("menuitem", { name: "New tree" }).click();
  };

  await newTree();
  const question = page.getByRole("dialog", { name: "Start a new tree?" });
  await question.getByRole("button", { name: "Cancel" }).click();
  await expect(question).toBeHidden();
  await expect(
    page.getByRole("button", { name: "File", exact: true }),
  ).toBeFocused();
  await expect(page.locator(".card")).toHaveCount(15);

  await newTree();
  await question.getByRole("button", { name: "Start a new tree" }).click();
  await expect(page.locator(".card")).toHaveCount(1);
  await expect(page.getByLabel("Given names")).toBeFocused();
});

test("importing asks before unsaved changes are lost", async ({ page }) => {
  await page.goto("./");
  await importFile(page, hartley);
  await makeUnsavedChange(page);
  const other = {
    name: "moss.ged",
    mimeType: "application/octet-stream",
    buffer: Buffer.from("0 HEAD\n0 @1@ INDI\n1 NAME Ann /Moss/\n0 TRLR"),
  };

  await importFile(page, other);
  const question = page.getByRole("dialog", { name: "Open moss.ged?" });
  await question.getByRole("button", { name: "Cancel" }).click();
  await expect(question).toBeHidden();
  await expect(page.getByRole("button", { name: /^Rose Hartley/ })).toHaveClass(
    /card--featured/,
  );

  await importFile(page, other);
  await question.getByRole("button", { name: "Open it" }).click();
  await expect(question).toBeHidden();
  await expect(page.getByRole("button", { name: /^Ann Moss/ })).toBeVisible();
  await expect(page.locator(".card")).toHaveCount(1);
});

test("on a phone a new tree starts from the menu", async ({ page }) => {
  await page.setViewportSize({ width: 320, height: 667 });
  await page.goto("./");
  await page.getByRole("button", { name: "Menu" }).click();
  await page.getByRole("button", { name: "New…" }).click();
  await expect(page.getByLabel("Given names")).toBeFocused();
  await page
    .getByRole("complementary", { name: "Selected person" })
    .getByRole("button", { name: "Hide details" })
    .click();

  await page.getByRole("button", { name: "Menu" }).click();
  for (const name of ["New…", "Import…", "Export…", "Share"]) {
    const tile = page.getByRole("dialog").getByRole("button", { name });
    expect(
      await tile.evaluate(({ scrollWidth, clientWidth }) => ({
        fits: scrollWidth <= clientWidth,
      })),
    ).toEqual({ fits: true });
  }
});

/** A picture as a phone camera might take it: bigger than a card needs. */
async function bigPhoto(page: Page): Promise<Upload> {
  const dataUrl = await page.evaluate(() => {
    const canvas = document.createElement("canvas");
    canvas.width = 2000;
    canvas.height = 1500;
    return canvas.toDataURL("image/png");
  });
  return {
    name: "rose.png",
    mimeType: "image/png",
    buffer: Buffer.from(dataUrl.split(",")[1] ?? "", "base64"),
  };
}

async function choosePhotoForRose(page: Page, file: Upload): Promise<void> {
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await page.getByRole("button", { name: "Edit details" }).click();
  const chooser = page.waitForEvent("filechooser");
  await page.getByRole("button", { name: "Choose photo…" }).click();
  await (await chooser).setFiles(file);
}

async function expectRosesPhotoInPanel(page: Page): Promise<void> {
  await page.getByRole("button", { name: /^Rose Hartley/ }).click();
  await expect(
    page
      .getByRole("complementary", { name: "Selected person" })
      .locator("img.photo--large"),
  ).toHaveAttribute("src", /^data:image\/jpeg;base64,/);
}

test("uploads a photo, made smaller, and exports it with the tree as a .gdz file that opens again", async ({
  page,
}) => {
  const errors = collectErrors(page);
  await choosePhotoForRose(page, await bigPhoto(page));

  const photo = page.getByRole("img", { name: "Photo of Rose Hartley" });
  await expect(photo).toHaveAttribute("src", /^data:image\/jpeg;base64,/);
  expect(
    await photo.evaluate((image: HTMLImageElement) => [
      image.naturalWidth,
      image.naturalHeight,
    ]),
  ).toEqual([512, 384]);
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);

  const saved = await exportToDevice(page);
  expect(saved.suggestedFilename()).toBe("hartley.gdz");
  const archive = await readFile(await saved.path());

  await importFile(page, {
    name: "copy.gdz",
    mimeType: "application/octet-stream",
    buffer: archive,
  });
  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "The Hartley family",
  );
  await expectRosesPhotoInPanel(page);
  expect(errors).toEqual([]);
});

test("a photo stays after reloading the page", async ({ page }) => {
  const errors = collectErrors(page);
  await choosePhotoForRose(page, await bigPhoto(page));
  await expect(
    page.getByRole("img", { name: "Photo of Rose Hartley" }),
  ).toBeVisible();

  await page.reload();

  await expectRosesPhotoInPanel(page);
  expect(errors).toEqual([]);
});

test("a file that is not a photo says so", async ({ page }) => {
  await choosePhotoForRose(page, {
    name: "notes.png",
    mimeType: "image/png",
    buffer: Buffer.from("not a picture"),
  });

  await expect(page.getByRole("alert")).toHaveText(
    "That file is not a photo this browser can open.",
  );
});

test("clicking the title shows what is known about the tree, to edit and to undo", async ({
  page,
}) => {
  const errors = collectErrors(page);
  await page.goto("./");
  await importFile(page, {
    name: "trad.ged",
    mimeType: "application/octet-stream",
    buffer: Buffer.from(
      [
        "0 HEAD",
        "1 SOUR Disgen",
        "2 VERS 8.2a",
        "1 FILE trad.ged",
        "0 @S@ SUBM",
        "1 NAME Nils Andersson",
        "0 @1@ INDI",
        "1 NAME Anna /Persdotter/",
        "0 TRLR",
      ].join("\r\n"),
      "latin1",
    ),
  });
  const title = page.getByRole("heading", { level: 1 }).getByRole("button");
  await title.click();

  const panel = page.getByRole("complementary", { name: "About this tree" });
  await expect(panel).toContainText("Nils Andersson");
  await expect(panel).toContainText("Disgen 8.2a");
  await panel.getByRole("button", { name: "Edit details" }).click();
  const name = panel.getByRole("textbox", { name: "Name of the tree" });
  await expect(name).toBeFocused();
  await name.fill("The Anderssons");
  await panel.getByRole("textbox", { name: "Description" }).fill("From Skåne");
  await panel.getByRole("textbox", { name: "Description" }).press("Tab");
  await expect(title).toHaveText("The Anderssons");
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);

  await panel.getByRole("button", { name: "Done" }).click();
  await expect(panel).toContainText("From Skåne");
  await page.getByRole("button", { name: "Undo" }).click();
  await expect(panel).not.toContainText("From Skåne");
  await expect(title).toHaveText("The Anderssons");
  await title.click();
  await expect(panel).toBeHidden();
  expect(errors).toEqual([]);
});

test("records a full date, a christening and a divorce", async ({ page }) => {
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: /^Albert Hartley/ }).click();
  await page.getByRole("button", { name: "Edit details" }).click();
  const panel = page.getByRole("complementary", { name: "Selected person" });

  await panel.getByRole("textbox", { name: "Birth date" }).fill("16 May 1895");
  const christened = panel.getByRole("textbox", { name: "Christening date" });
  await christened.fill("about June 1895");
  await christened.press("Tab");
  await panel.getByRole("combobox", { name: "Sex" }).selectOption("Male");
  await panel.getByRole("checkbox", { name: "Divorced" }).check();
  await panel.getByRole("textbox", { name: "Divorce date" }).fill("1943");
  await panel.getByRole("button", { name: "Done" }).click();

  for (const fact of ["16 May 1895", "about June 1895", "Male", "1943"]) {
    await expect(panel.getByText(fact, { exact: true })).toBeVisible();
  }
  await expect(
    page.getByRole("button", { name: /^Albert Hartley.*1895/ }),
  ).toBeVisible();
});

async function rename(page: Page, from: RegExp, to: string): Promise<void> {
  await page.getByRole("button", { name: from }).click();
  await page.getByRole("button", { name: "Edit details" }).click();
  await page.getByRole("textbox", { name: "Given names" }).fill(to);
  await page.getByRole("textbox", { name: "Given names" }).press("Enter");
  await page.getByRole("button", { name: "Done" }).click();
}

test("shares a tree by link, and both tabs see each other's changes", async ({
  page,
  context,
}) => {
  const errors = collectErrors(page);
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: "Share" }).click();
  const share = page.getByRole("dialog", { name: "Share" });
  const link = await share
    .getByRole("textbox", { name: "Link to this tree" })
    .inputValue();
  expect(link).toMatch(/#room=[\w-]+,[\w-]+$/);
  expect(page.url()).toBe(link);
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);
  await page.keyboard.press("Escape");
  await expect(share).toBeHidden();
  await expect(page.getByRole("button", { name: "Share" })).toBeFocused();

  const other = await context.newPage();
  const otherErrors = collectErrors(other);
  await other.goto(link);
  await expect(other.getByRole("heading", { level: 1 })).toHaveText(
    "The Hartley family",
  );
  await expect(other.locator(".card")).toHaveCount(15);

  await rename(other, /^Rose Hartley/, "Rosie");
  await expect(
    page.getByRole("button", { name: /^Rosie Hartley/ }),
  ).toBeVisible();

  await rename(page, /^William Hartley/, "Bill");
  await expect(
    other.getByRole("button", { name: /^Bill Hartley/ }),
  ).toBeVisible();

  // Undo reverts only this tab's own change.
  await page.getByRole("button", { name: "Undo" }).click();
  await expect(
    other.getByRole("button", { name: /^William Hartley/ }),
  ).toBeVisible();
  await expect(
    page.getByRole("button", { name: /^Rosie Hartley/ }),
  ).toBeVisible();

  // Reloading rejoins with the shared tree.
  await other.reload();
  await expect(
    other.getByRole("button", { name: /^Rosie Hartley/ }),
  ).toBeVisible();

  await page.getByRole("button", { name: "Share" }).click();
  await page.getByRole("button", { name: "Stop sharing" }).click();
  expect(page.url()).not.toContain("#");
  await rename(page, /^Ellen Hartley née/, "Nell");
  await expect(
    page.getByRole("button", { name: /^Nell Hartley née/ }),
  ).toBeVisible();
  await expect(
    other.getByRole("button", { name: /^Ellen Hartley née/ }),
  ).toBeVisible();
  expect(errors).toEqual([]);
  expect(otherErrors).toEqual([]);
});

test("someone added while a tab was offline shows in the others once it is back", async ({
  page,
  context,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: "Share" }).click();
  const link = await page
    .getByRole("textbox", { name: "Link to this tree" })
    .inputValue();
  await page.keyboard.press("Escape");

  const other = await context.newPage();
  let offline = false;
  let goOffline = (): Promise<void> => Promise.resolve();
  await other.routeWebSocket(/\/rooms\//, async (socket) => {
    if (offline) {
      await socket.close();
      return;
    }
    socket.connectToServer();
    goOffline = (): Promise<void> => {
      offline = true;
      return socket.close();
    };
  });
  await other.goto(link);
  await expect(other.locator(".card")).toHaveCount(15);

  await goOffline();
  await other.getByRole("button", { name: /^Rose Hartley/ }).click();
  await other.getByRole("button", { name: "Edit details" }).click();
  await other
    .getByRole("group", { name: "Add a relative" })
    .getByRole("button", { name: "Child" })
    .click();
  await expect(other.locator(".card")).toHaveCount(16);
  await expect(page.locator(".card")).toHaveCount(15);

  offline = false;
  await expect(page.locator(".card")).toHaveCount(16);
});

test("opening Share again before the relay answers does not connect twice", async ({
  page,
}) => {
  let socketsOpened = 0;
  await page.exposeFunction("countSocket", () => {
    socketsOpened += 1;
  });
  await page.addInitScript(`
    window.WebSocket = class extends EventTarget {
      constructor() {
        super();
        window.countSocket();
      }
    };`);
  await page.goto("./");
  await importFile(page, hartley);
  const share = page.getByRole("button", { name: "Share" });

  await share.click();
  await expect.poll(() => socketsOpened).toBe(1);
  await expect(page.getByText("Making a link…")).toBeVisible();
  await page.keyboard.press("Escape");
  await share.click();
  await expect(page.getByText("Making a link…")).toBeVisible();
  await page.evaluate(() => crypto.subtle.digest("SHA-256", new Uint8Array()));
  expect(socketsOpened).toBe(1);
});

test("a tab opening a shared tree keeps its own tree for when it leaves", async ({
  page,
  context,
}) => {
  await page.goto("./");
  await importFile(page, hartley);
  await page.getByRole("button", { name: "Share" }).click();
  const link = await page
    .getByRole("textbox", { name: "Link to this tree" })
    .inputValue();

  const other = await context.newPage();
  await other.goto("./");
  await other
    .getByRole("button", { name: "John Doe: start a new tree" })
    .click();
  await expect(other.locator(".card")).toHaveCount(1);
  await other.goto(link);
  await expect(other.locator(".card")).toHaveCount(15);

  await other.goBack();
  await expect(other.getByRole("heading", { level: 1 })).toHaveText(
    "Our family",
  );
  await expect(other.locator(".card")).toHaveCount(1);
});

test("a shared tree brings its photos, and a photo added by another tab arrives too", async ({
  page,
  context,
}) => {
  await choosePhotoForRose(page, await bigPhoto(page));
  await page.getByRole("button", { name: "Done" }).click();
  await page.getByRole("button", { name: "Share" }).click();
  const link = await page
    .getByRole("textbox", { name: "Link to this tree" })
    .inputValue();

  const other = await context.newPage();
  const otherErrors = collectErrors(other);
  await other.goto(link);
  await expectRosesPhotoInPanel(other);

  await other.getByRole("button", { name: /^Albert Hartley/ }).click();
  await other.getByRole("button", { name: "Edit details" }).click();
  const chooser = other.waitForEvent("filechooser");
  await other.getByRole("button", { name: "Choose photo…" }).click();
  await (await chooser).setFiles(await bigPhoto(other));
  await expect(
    page.getByRole("button", { name: /^Albert Hartley/ }).locator("img"),
  ).toHaveAttribute("src", /^data:image\/jpeg;base64,/);
  expect(otherErrors).toEqual([]);
});
