import { expect, test } from "@playwright/test";
import {
  collectErrors,
  expectAccessible,
  filterToAncestorsOfMargaret,
  openFilter,
  openHartley,
} from "./helpers.ts";

for (const [screen, viewport] of [
  ["a phone", { width: 320, height: 667 }],
  ["a wide screen", { width: 1280, height: 800 }],
] as const) {
  test(`on ${screen} the toolbar's filter opens a sheet from the bottom that limits the chart to someone's nearest relatives`, async ({
    page,
  }) => {
    const errors = collectErrors(page);
    await page.setViewportSize(viewport);
    await page.emulateMedia({ reducedMotion: "reduce" });
    await openHartley(page);
    const filter = page.getByRole("button", { name: "Filter" });
    await expect(filter).toBeInViewport({ ratio: 1 });
    await openFilter(page);

    const sheet = page.getByRole("dialog", { name: "Filter" });
    await expect(sheet).toBeInViewport({ ratio: 1 });
    const bottomOfSheet = await sheet.evaluate(
      (element) => element.getBoundingClientRect().bottom,
    );
    expect(bottomOfSheet).toBeCloseTo(viewport.height);

    const cards = page.locator("#chart .card");
    await filterToAncestorsOfMargaret(page);
    await expect(cards).toHaveCount(7);
    await page.getByLabel("Generations away").selectOption("Up to 1");
    await expect(cards).toHaveCount(3);
    await expectAccessible(page);

    await page.keyboard.press("Escape");
    await expect(sheet).toBeHidden();
    await expect(filter).toBeFocused();
    await expect(
      page.getByText("Margaret Okafor’s ancestors, up to 1 generation away"),
    ).toBeVisible();

    await openFilter(page);
    await page.getByLabel("People").selectOption("Everyone");
    await expect(cards).toHaveCount(15);
    expect(errors).toEqual([]);
  });
}
