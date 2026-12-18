// spec: specs/todomvc-test-plan.md
// seed: seed.spec.ts

import { expect, test } from "@playwright/test";

test.describe("TodoMVC", () => {
  test("Clear completed todos", async ({ page }) => {
    // Navigate to TodoMVC app
    await page.goto("https://demo.playwright.dev/todomvc");

    // Add first todo 'Clean the house'
    await page
      .getByRole("textbox", { name: "What needs to be done?" })
      .fill("Clean the house");
    await page
      .getByRole("textbox", { name: "What needs to be done?" })
      .press("Enter");

    // Add second todo 'Do laundry'
    await page
      .getByRole("textbox", { name: "What needs to be done?" })
      .fill("Do laundry");
    await page
      .getByRole("textbox", { name: "What needs to be done?" })
      .press("Enter");

    // Mark 'Clean the house' as complete
    await page
      .getByRole("listitem")
      .filter({ hasText: "Clean the house" })
      .getByLabel("Toggle Todo")
      .click();

    // Click the 'Clear completed' button to remove completed todos
    await page.getByRole("button", { name: "Clear completed" }).click();

    // Verify only the active todo 'Do laundry' remains
    await expect(page.getByTestId("todo-title")).toHaveText(["Do laundry"]);
  });
});
