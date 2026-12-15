import { test, expect } from "@playwright/test";
import { HOST_AUTH } from "../../playwright.config";

// ---------------------------------------------------------------------------
// Host dashboard tests
//
// Verifies that Host users see the My Show and Air Breaks groups but NOT
// the staff groups, have a single-show display (not a dropdown), and correct
// user info.
// ---------------------------------------------------------------------------

test.use({ storageState: HOST_AUTH });

test.describe("Host dashboard", () => {
  test("sidebar shows the host groups, no staff group, and the host", async ({ page }) => {
    // Navigate directly to the host's show to skip the meta-refresh chain.
    await page.goto("/dashboard/shows/sunday-morning-jazz/episodes");
    const sidebar = page.locator("aside");

    await expect(sidebar.getByText("My Show", { exact: true })).toBeVisible();
    await expect(sidebar.getByText("Air Breaks", { exact: true })).toBeVisible();
    await expect(sidebar.getByRole("link", { name: "Episodes", exact: true })).toBeVisible();
    for (const name of ["Show Settings", "Station IDs", "Ephemeral"]) {
      await expect(sidebar.getByRole("link", { name }), name).toBeVisible();
    }

    for (const group of ["Stream", "Content", "People", "Store"]) {
      await expect(sidebar.getByText(group, { exact: true }), group).not.toBeAttached();
    }
    // The exact regex distinguishes Shows from "Show Settings".
    for (const name of ["Users", /^Shows$/, "Station Blog", /^Status$/, "PSAs"]) {
      await expect(sidebar.getByRole("link", { name }), String(name)).not.toBeAttached();
    }

    // With one show, the selector renders as a <span> and not a <select>.
    // Scope to the header to avoid matching episode description text.
    await expect(page.locator("#show-selector")).not.toBeAttached();
    await expect(
      page.locator("header").getByText("Sunday Morning Jazz", { exact: true })
    ).toBeVisible();

    await expect(sidebar.getByText("Smooth Sullivan", { exact: true })).toBeVisible();
    // Scope to the user info footer, which holds the role.
    await expect(
      sidebar.locator(".mt-auto").locator("span.text-xs", { hasText: /^Host$/ })
    ).toBeVisible();
  });

  // App/Auth/GateSpec.hs covers the gate for each admin route. This test
  // checks that the browser follows the redirect chain.
  test("an admin page redirects Host to dashboard home", async ({ page }) => {
    await page.goto("/dashboard/users");
    // Host gets NotAuthorized → redirected to /dashboard → meta-refresh to episodes.
    await page.waitForURL(/\/dashboard\/shows\/[^/]+\/episodes/);
  });
});
