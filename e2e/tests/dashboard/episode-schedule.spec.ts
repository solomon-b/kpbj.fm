import { test, expect, type Page } from "@playwright/test";
import { ADMIN_AUTH, HOST_AUTH } from "../../playwright.config";

// ---------------------------------------------------------------------------
// Episode Schedule State Transition tests
//
// Covers the schedule section behaviour on the episode edit form:
// - Unscheduled episodes (NULL schedule_template_id / scheduled_at)
// - Scheduled episodes (has a schedule slot)
// - State transitions: keep unscheduled, assign slot, keep slot, reschedule
// - Host visibility: past episodes hide the schedule section
//
// Depends on mock-data/10a_unscheduled_episodes.sql inserting one unscheduled
// episode for sunday-morning-jazz with description
// "Unscheduled jazz episode for e2e testing".
//
// Form builder note: the schedule field is a group of tiles. Each tile is a
// label around a radio input with the name "scheduled_date". The input is
// hidden from view, so a test clicks the label. The tile for no slot has an
// empty value.
// ---------------------------------------------------------------------------

const SHOW_SLUG = "sunday-morning-jazz";
const LIST_URL = `/dashboard/shows/${SHOW_SLUG}/episodes`;
const UNSCHEDULED_DESC = "Unscheduled jazz episode for e2e testing";

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

function unscheduledRow(page: Page) {
  return page.locator("#episodes-table-body tr", { hasText: UNSCHEDULED_DESC });
}

// Find the unscheduled episode's row and navigate to its edit page.
async function navigateToEdit(page: Page) {
  await page.goto(LIST_URL);
  await expect(unscheduledRow(page)).toBeVisible();
  await unscheduledRow(page).getByRole("link", { name: "Edit", exact: true }).click();
  await page.waitForURL(/\/dashboard\/shows\/sunday-morning-jazz\/episodes\/\d+\/edit/);
}

// Submit the edit form and wait for redirect back to the episode list.
// The HTMX form POSTs and returns HX-Redirect to the list page.
async function submitAndWaitForList(page: Page) {
  await page.getByRole("button", { name: "SAVE CHANGES" }).click();
  // Wait until we leave the /edit page — HTMX redirects to the list URL.
  await page.waitForURL((url) => !url.pathname.includes("/edit"));
  await expect(page.locator("#banner-container")).toContainText(/updated/i);
}

// The radio input of the tile with the given value.
function slotInput(page: Page, value: string) {
  return page.locator(`input[name="scheduled_date"][value="${value}"]`);
}

// Select the tile with the given value. The empty value is the tile for no
// slot.
async function selectSlot(page: Page, value: string) {
  await page.locator(`label[for="scheduled_date-${value}"]`).click();
  await expect(slotInput(page, value)).toBeChecked();
}

// The value of the slot tile marked "CURRENT".
async function currentSlot(page: Page): Promise<string> {
  const input = page
    .locator("label", { hasText: "CURRENT" })
    .locator('input[name="scheduled_date"]');
  await expect(input).toBeAttached();
  const value = await input.getAttribute("value");
  expect(value).toBeTruthy();
  return value!;
}

// The values of the slot tiles that can be picked.
async function slotOptions(page: Page): Promise<string[]> {
  return await page
    .locator("input[name='scheduled_date']:not([value='']):not([disabled])")
    .evaluateAll((els) => els.map((el) => el.getAttribute("value") ?? ""));
}

// ---------------------------------------------------------------------------
// Past episode schedule visibility (HOST)
// ---------------------------------------------------------------------------

test.describe("Past episode schedule visibility", () => {
  test.use({ storageState: HOST_AUTH });

  test("host cannot see schedule section for past episodes", async ({ page }) => {
    await page.goto(LIST_URL);
    // All mock episodes from 10_episodes.sql are in the past (past 3 weeks).
    // Pick a row that is NOT the unscheduled one.
    const pastRow = page
      .locator("#episodes-table-body tr")
      .filter({ hasNotText: UNSCHEDULED_DESC })
      .first();
    await expect(pastRow).toBeVisible();

    await pastRow.getByRole("link", { name: "Edit", exact: true }).click();
    await page.waitForURL(/\/dashboard\/shows\/sunday-morning-jazz\/episodes\/\d+\/edit/);

    // The schedule slot section is hidden for a past episode when the
    // user is a host (not staff).
    await expect(page.getByText("SCHEDULE SLOT")).not.toBeVisible();
  });
});

// ---------------------------------------------------------------------------
// Unscheduled display and schedule state transitions (ADMIN)
//
// One test, because each step changes the episode that the next step edits.
// ---------------------------------------------------------------------------

test.describe("Schedule state transitions", () => {
  test.use({ storageState: ADMIN_AUTH });

  test("unscheduled episode moves through the schedule states", async ({ page }) => {
    await test.step("list and detail show the episode as unscheduled", async () => {
      await page.goto(LIST_URL);
      await expect(unscheduledRow(page)).toContainText("UNSCHEDULED");
      await unscheduledRow(page).locator("td").first().click();
      await page.waitForURL(/\/dashboard\/shows\/sunday-morning-jazz\/episodes\/\d+/);
      await expect(page.locator("text=Scheduled: Unscheduled")).toBeVisible();
    });

    await test.step("keep unscheduled episode unscheduled on edit", async () => {
      await navigateToEdit(page);
      // The tile for no slot is selected when the form opens.
      await expect(slotInput(page, "")).toBeChecked();
      await selectSlot(page, "");
      await submitAndWaitForList(page);
      await expect(unscheduledRow(page)).toContainText("UNSCHEDULED");
    });

    await test.step("assign schedule slot to unscheduled episode", async () => {
      await navigateToEdit(page);
      const [firstSlot] = await slotOptions(page);
      expect(firstSlot).toBeTruthy();
      await selectSlot(page, firstSlot);
      await submitAndWaitForList(page);
      await expect(unscheduledRow(page)).not.toContainText("UNSCHEDULED");
    });

    await test.step("keep current slot on scheduled episode", async () => {
      await navigateToEdit(page);
      // The tile of the current slot is selected when the form opens.
      const current = await currentSlot(page);
      await expect(slotInput(page, current)).toBeChecked();
      await selectSlot(page, current);
      await submitAndWaitForList(page);
      await expect(unscheduledRow(page)).not.toContainText("UNSCHEDULED");
    });

    await test.step("reschedule episode to different slot", async () => {
      await navigateToEdit(page);
      const current = await currentSlot(page);
      const other = (await slotOptions(page)).find((v) => v && v !== current);
      expect(other).toBeTruthy();
      await selectSlot(page, other!);
      await submitAndWaitForList(page);
      await expect(unscheduledRow(page)).not.toContainText("UNSCHEDULED");
    });
  });
});
