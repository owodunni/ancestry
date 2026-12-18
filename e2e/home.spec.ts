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

test("highlighting a direct line fades everyone else", async ({ page }) => {
  await page.goto("./");
  const directLine = page.getByRole("button", { name: "Lily’s direct line" });

  await directLine.click();

  await expect(directLine).toHaveAttribute("aria-pressed", "true");
  await expect(
    page.getByText("Direct ancestors of Lily · 11 people"),
  ).toBeVisible();
  await expect(
    page.getByRole("button", { name: /^William Hartley/ }),
  ).toHaveClass(/is-dimmed/);
  await expect(
    page.getByRole("button", { name: /^Thomas Hartley/ }),
  ).not.toHaveClass(/is-dimmed/);

  await directLine.click();
  await expect(page.locator(".card.is-dimmed")).toHaveCount(0);
});
