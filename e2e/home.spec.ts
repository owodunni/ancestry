import AxeBuilder from "@axe-core/playwright";
import { expect, test, type Page } from "@playwright/test";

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

test("shows the sample family without errors or accessibility problems", async ({
  page,
}) => {
  const errors = collectErrors(page);

  await page.goto("./");

  await expect(page).toHaveTitle("Ancestry");
  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "Lily Chen’s family",
  );
  await expect(page.locator(".card")).toHaveCount(15);
  await expect(page.locator("svg.connectors path")).toHaveCount(14);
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
  const william = page.getByRole("button", { name: /^William Hartley/ });
  const panel = page.getByRole("complementary", { name: "Selected person" });
  await expect(panel).toBeVisible();
  await expect(panel).not.toContainText("What we know");
  await expect(panel).not.toContainText("Photo");

  await william.click();
  await expect(panel).toBeHidden();
  await expect(william).toHaveAttribute("aria-pressed", "false");

  await william.click();
  await expect(panel).toBeVisible();
});

test("the theme switches to dark colours", async ({ page }) => {
  await page.emulateMedia({ colorScheme: "dark" });
  await page.goto("./");
  const background = await page
    .locator("body")
    .evaluate((body) => getComputedStyle(body).backgroundColor);
  expect(background).toBe("rgb(29, 26, 22)");
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);
});
