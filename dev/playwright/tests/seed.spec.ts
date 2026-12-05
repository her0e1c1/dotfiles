import { test } from "@playwright/test";

test.describe("Test group", () => {
  // biome-ignore lint/correctness/noUnusedFunctionParameters: naming page makes Playwright set up the browser page that test agents start from.
  test("seed", async ({ page }) => {
    // generate code here.
  });
});
