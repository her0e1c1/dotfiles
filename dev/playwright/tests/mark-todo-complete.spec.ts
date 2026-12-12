// spec: specs/todomvc-test-plan.md
// seed: seed.spec.ts

import { expect, test } from "@playwright/test";

test.describe("TodoMVC", () => {
  test("Mark todo as complete", async ({ page }) => {
    // Navigate to TodoMVC app
    await page.goto("https://demo.playwright.dev/todomvc");

    // Type a new todo item 'Read a book'
    await page
      .getByRole("textbox", { name: "What needs to be done?" })
      .fill("Read a book");
    await page
      .getByRole("textbox", { name: "What needs to be done?" })
      .press("Enter");

    // Click the toggle checkbox to mark the todo as complete
    const toggle = page.getByRole("checkbox", { name: "Toggle Todo" });
    const clearCompleted = page.getByRole("button", {
      name: "Clear completed",
    });
    await toggle.check();

    // Verify the Toggle Todo checkbox is checked (todo is completed)
    await expect(toggle).toBeChecked();

    // Verify item count shows '0 items left'
    await expect(page.getByText("0 items left", { exact: true })).toBeVisible();
    await expect(clearCompleted).toBeVisible();

    await toggle.uncheck();
    await expect(toggle).not.toBeChecked();
    await expect(page.getByText("1 item left", { exact: true })).toBeVisible();
    await expect(clearCompleted).toBeHidden();
  });
});
