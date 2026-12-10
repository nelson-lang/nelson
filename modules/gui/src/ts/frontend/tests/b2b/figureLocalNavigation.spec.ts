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
// Starts a script that holds the engine for five seconds and fronts the figure again.
async function holdEngine(page: Page) {
  await runLine(page, 'tic; while toc < 5, end', false);
  await expect(page.locator('.statusbar')).not.toHaveText(/Ready$/, { timeout: 10_000 });
  await showTab(page, 'Figure 1');
}
//=============================================================================
test('pans and zooms a figure at once while the engine runs a script', async ({ page }) => {
  test.setTimeout(240_000);
  await page.goto('/');
  await runLine(page, "close('all'); f = figure(); plot(1:10); ax = gca(); drawnow();");
  const [x0, x1, y0, y1] = await engineValue(page, '[ax.XLim, ax.YLim]');
  const [, , widthFrac] = await engineValue(page, 'ax.Position');
  await showTab(page, 'Figure 1');
  const drawing = page.locator('.figure-panel__canvas').first();
  await expect(drawing).toBeVisible({ timeout: 30_000 });
  const box = (await drawing.boundingBox())!;
  const cx = box.x + box.width / 2;
  const cy = box.y + box.height / 2;

  // A pan drag on the plot while the script runs: the picture follows the pointer.
  await holdEngine(page);
  await page.mouse.move(cx, cy);
  await page.waitForTimeout(400);
  const still = await drawing.screenshot();
  await page.mouse.down();
  for (let step = 1; step <= 30; step++) {
    await page.mouse.move(cx - 4 * step, cy);
    await page.waitForTimeout(16);
  }
  const held = await drawing.screenshot();
  await expect(page.locator('.statusbar')).not.toHaveText(/Ready$/);
  await page.mouse.up();
  expect(held.equals(still)).toBe(false);
  await expect(page.locator('.statusbar')).toHaveText(/Ready$/, { timeout: 60_000 });
  // The engine reaches the limits of the gesture: 120 pixels of an axes box this wide.
  const shift = (120 / (box.width * widthFrac)) * (x1 - x0);
  await expect
    .poll(async () => (await engineValue(page, 'ax.XLim'))[0] - x0, { timeout: 20_000 })
    .toBeCloseTo(shift, 1);
  const [panned0, panned1, panY0, panY1] = await engineValue(page, '[ax.XLim, ax.YLim]');
  expect(Math.abs(panned0 - x0 - shift)).toBeLessThan(0.02 * (x1 - x0));
  expect(Math.abs(panned1 - x1 - shift)).toBeLessThan(0.02 * (x1 - x0));
  expect(Math.abs(panY0 - y0)).toBeLessThan(1e-9);
  expect(Math.abs(panY1 - y1)).toBeLessThan(1e-9);
  await runLine(page, "asserts.isequal({ax.XLimMode, ax.YLimMode}, {'manual', 'manual'})");

  // A wheel zoom on a surface while the script runs: the limits narrow at once, the plot box
  // and the view angle keeping their size.
  await runLine(
    page,
    'clf(f); surf(peaks); ax = gca(); drawnow(); va0 = ax.CameraViewAngle; spans0 = [diff(ax.XLim) diff(ax.YLim) diff(ax.ZLim)];'
  );
  await showTab(page, 'Figure 1');
  await expect(page.locator('canvas[data-figure-renderer="webgl2"]').first()).toBeVisible({
    timeout: 30_000,
  });
  await page.waitForTimeout(1000);
  await holdEngine(page);
  await page.mouse.move(cx, cy);
  await page.waitForTimeout(400);
  const flat = await drawing.screenshot();
  for (let tick = 0; tick < 20; tick++) {
    await page.mouse.wheel(0, -20);
    await page.waitForTimeout(16);
  }
  await page.waitForTimeout(100);
  const zoomed = await drawing.screenshot();
  await expect(page.locator('.statusbar')).not.toHaveText(/Ready$/);
  expect(zoomed.equals(flat)).toBe(false);
  await expect(page.locator('.statusbar')).toHaveText(/Ready$/, { timeout: 60_000 });
  // Twenty wheel ticks of 20 pixels narrow each range by exp(20 * 20 * 0.002).
  await expect
    .poll(async () => engineValue(page, '[diff(ax.XLim) diff(ax.YLim) diff(ax.ZLim)] ./ spans0'), {
      timeout: 20_000,
    })
    .toEqual([1, 2, 3].map(() => expect.closeTo(Math.exp(-0.8), 6)));
  await runLine(
    page,
    "asserts.isequal({ax.XLimMode, ax.YLimMode, ax.ZLimMode, ax.CameraViewAngleMode}, {'manual', 'manual', 'manual', 'auto'}); asserts.isapprox(ax.CameraViewAngle, va0, 1e-12); close(f)"
  );
});
//=============================================================================
