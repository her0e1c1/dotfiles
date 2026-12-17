// spec: specs/todomvc-test-plan.md
// seed: seed.spec.ts

import { expect, test } from "@playwright/test";

test.describe("TodoMVC", () => {
  test("Filter todos by Active and Completed", async ({ page }) => {
    // Navigate to TodoMVC app
    await page.goto("https://demo.playwright.dev/todomvc");

    // Add first todo 'Buy milk'
    await page
      .getByRole("textbox", { name: "What needs to be done?" })
      .fill("Buy milk");
    await page
      .getByRole("textbox", { name: "What needs to be done?" })
      .press("Enter");

    // Add second todo 'Walk the dog'
    await page
      .getByRole("textbox", { name: "What needs to be done?" })
      .fill("Walk the dog");
    await page
      .getByRole("textbox", { name: "What needs to be done?" })
      .press("Enter");

    // Mark 'Buy milk' as complete by clicking its Toggle Todo checkbox
    await page
      .getByRole("listitem")
      .filter({ hasText: "Buy milk" })
      .getByLabel("Toggle Todo")
      .click();

    // Click the 'Active' filter to show only active todos
    await page.getByRole("link", { name: "Active" }).click();

    // Verify the Active filter shows only 'Walk the dog'
    await expect(page.getByTestId("todo-title")).toHaveText(["Walk the dog"]);

    // Click the 'Completed' filter to show only completed todos
    await page.getByRole("link", { name: "Completed" }).click();

    // Verify the Completed filter shows only 'Buy milk'
    await expect(page.getByTestId("todo-title")).toHaveText(["Buy milk"]);
  });
});
