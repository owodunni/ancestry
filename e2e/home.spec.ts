import AxeBuilder from "@axe-core/playwright";
import { expect, test } from "@playwright/test";

test("home page greets the world without errors", async ({ page }) => {
  const errors: string[] = [];
  page.on("pageerror", (error) => errors.push(error.message));
  page.on("console", (message) => {
    if (message.type() === "error" || message.type() === "warning") {
      errors.push(`${message.type()}: ${message.text()}`);
    }
  });

  await page.goto("./");

  await expect(page).toHaveTitle("Ancestry");
  await expect(page.getByRole("heading", { level: 1 })).toHaveText(
    "Hello, World!",
  );
  const accessibility = await new AxeBuilder({ page }).analyze();
  expect(accessibility.violations).toEqual([]);
  expect(errors).toEqual([]);
});
