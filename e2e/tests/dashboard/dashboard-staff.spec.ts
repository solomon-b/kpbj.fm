import { test, expect } from "@playwright/test";
import { STAFF_AUTH } from "../../playwright.config";

// ---------------------------------------------------------------------------
// Staff dashboard tests
//
// Verifies that Staff users see every group of the sidebar, without the
// admin items, and correct user info.
//
// Staff users are NOT in the show_hosts table, so they have no shows.
// We navigate to /dashboard/users (a non-show-scoped page) to test the
// sidebar layout.
// ---------------------------------------------------------------------------

test.use({ storageState: STAFF_AUTH });

test.describe("Staff dashboard", () => {
  test("sidebar shows every group without the admin items", async ({ page }) => {
    await page.goto("/dashboard/users");
    const sidebar = page.locator("aside");

    for (const group of ["My Show", "Air Breaks", "Stream", "Content", "People", "Store"]) {
      await expect(sidebar.getByText(group, { exact: true }), group).toBeVisible();
    }

    // The users page is not about a show, so Episodes and Show Settings go
    // to the current show route.
    await expect(
      sidebar.getByRole("link", { name: "Episodes", exact: true })
    ).toHaveAttribute("href", "/dashboard/current-show/episodes");
    await expect(
      sidebar.getByRole("link", { name: "Show Settings" })
    ).toHaveAttribute("href", "/dashboard/current-show/settings");

    // The exact regex distinguishes Shows from "Show Settings".
    for (const name of [
      "Station IDs",
      "Ephemeral",
      "Users",
      /^Shows$/,
      "Station Blog",
      "Events",
      "Missing Episodes",
      "Site Pages",
    ]) {
      await expect(sidebar.getByRole("link", { name }), String(name)).toBeVisible();
    }

    // Status is admin-only. It is guarded by `when isAdmin`.
    await expect(sidebar.getByRole("link", { name: "Status", exact: true })).not.toBeAttached();

    await expect(sidebar.getByText("Staff Member", { exact: true })).toBeVisible();
    await expect(
      sidebar.locator(".mt-auto").locator("span.text-xs", { hasText: /^Staff$/ })
    ).toBeVisible();
  });
});
