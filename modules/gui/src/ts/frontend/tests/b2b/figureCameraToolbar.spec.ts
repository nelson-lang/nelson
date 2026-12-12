//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, test, type Page } from '@playwright/test';
import { engineValue, runLine, showTab } from './helpers';
//=============================================================================
// cameratoolbar: a press on a camera mode tool, then a drag in the figure, moves the camera.
//=============================================================================
async function expectEngine(page: Page, expression: string) {
  await expect
    .poll(async () => (await engineValue(page, `double(${expression})`))[0], { timeout: 20_000 })
    .toBe(1);
  await showTab(page, 'Figure 1');
}
//=============================================================================
async function drag(page: Page, dx: number, dy: number) {
  const drawing = page.locator('.figure-panel__canvas').first();
  await expect(drawing).toBeVisible({ timeout: 30_000 });
  const box = (await drawing.boundingBox())!;
  const x = Math.round(box.x + box.width / 2);
  const y = Math.round(box.y + box.height / 2);
  await page.mouse.move(x, y);
  await page.mouse.down();
  for (let k = 1; k <= 8; k++) {
    await page.mouse.move(x + (dx * k) / 8, y + (dy * k) / 8);
  }
  await page.mouse.up();
}
//=============================================================================
test('camera toolbar: orbit and roll by dragging, principal axis and reset', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    "close('all'); f = figure(); surf(peaks(20)); ax = gca(); h = cameratoolbar(f); v0 = ax.View;"
  );
  await showTab(page, 'Figure 1');
  const tools = page.locator('.figure-toolbar button');
  await expect(tools).toHaveCount(16, { timeout: 30_000 });
  await expect(tools.first()).toHaveAttribute('title', 'Orbit Camera');
  // the principal axis z is pressed, no mode yet
  await expect(tools.nth(9)).toHaveAttribute('aria-pressed', 'true');
  await expect(tools.first()).toHaveAttribute('aria-pressed', 'false');
  // orbit: a drag to the left turns the camera about z
  await tools.first().click();
  await expectEngine(page, "strcmp(cameratoolbar(f, 'GetMode'), 'orbit')");
  await expect(tools.first()).toHaveAttribute('aria-pressed', 'true');
  await drag(page, -80, 0);
  await expectEngine(page, 'abs(ax.View(1) - v0(1)) > 10 && abs(ax.View(2) - v0(2)) < 3');
  // roll: a drag turns the up vector
  await tools.nth(6).click();
  await expectEngine(page, "strcmp(cameratoolbar(f, 'GetMode'), 'roll')");
  await expect(tools.first()).toHaveAttribute('aria-pressed', 'false');
  await runLine(page, 'up0 = ax.CameraUpVector;');
  await showTab(page, 'Figure 1');
  await drag(page, 60, 0);
  await expectEngine(
    page,
    'norm(ax.CameraUpVector / norm(ax.CameraUpVector) - up0 / norm(up0)) > 0.1'
  );
  // principal axis y, then the reset tool
  await tools.nth(8).click();
  await expectEngine(page, "strcmp(cameratoolbar(f, 'GetCoordSys'), 'y')");
  await tools.nth(14).click();
  await expectEngine(page, 'all(abs(ax.View - [-37.5 30]) < 1e-6)');
  // the second press on the mode tool leaves the mode and gives the mouse back
  await tools.nth(6).click();
  await expectEngine(
    page,
    "isempty(cameratoolbar(f, 'GetMode')) && isempty(f.WindowButtonDownFcn)"
  );
  await runLine(page, "close('all');");
});
//=============================================================================
