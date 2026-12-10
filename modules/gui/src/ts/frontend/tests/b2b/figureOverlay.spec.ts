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
// The marks of the window go to one layer over the figure; a function that waits for the
// mouse shows the crosshair and takes the press.
//=============================================================================
async function expectEngine(page: Page, expression: string) {
  await expect
    .poll(async () => (await engineValue(page, `double(${expression})`))[0], { timeout: 20_000 })
    .toBe(1);
}
//=============================================================================
test('one overlay for the marks, blocking input', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, "close('all'); f = figure(); plot(1:10); zoom(f, 'on'); drawnow();");
  await showTab(page, 'Figure 1');
  const overlay = page.locator('.figure-panel__overlay').first();
  await expect(overlay).toHaveCount(1, { timeout: 30_000 });
  await expect(overlay).toHaveCSS('pointer-events', 'none');
  // the band of a zoom drag is drawn in it
  const zoomLayer = page.locator('.figure-panel__zoom').first();
  await expect(zoomLayer).toBeVisible({ timeout: 20_000 });
  const box = (await zoomLayer.boundingBox())!;
  await page.mouse.move(box.x + box.width * 0.4, box.y + box.height * 0.4);
  await page.mouse.down();
  await page.mouse.move(box.x + box.width * 0.5, box.y + box.height * 0.5, { steps: 4 });
  await expect(overlay.locator('.figure-panel__zoomband')).toHaveCount(1);
  await expect(zoomLayer.locator('.figure-panel__zoomband')).toHaveCount(0);
  await page.mouse.up();
  await expect(overlay.locator('.figure-panel__zoomband')).toHaveCount(0);
  // ginput: the crosshair, then a press gives the point
  await runLine(page, "zoom(f, 'off'); drawnow();");
  await runLine(page, '[gx, gy] = ginput(1);', false);
  await showTab(page, 'Figure 1');
  const canvas = page.locator('.figure-panel__canvas').first();
  await expect(overlay).toHaveAttribute('data-blocking-input', 'true', { timeout: 20_000 });
  await expect(canvas).toHaveCSS('cursor', 'crosshair');
  const stage = (await canvas.boundingBox())!;
  await page.mouse.click(stage.x + stage.width * 0.5, stage.y + stage.height * 0.5);
  await expectEngine(page, "exist('gx', 'var') && isscalar(gx) && isfinite(gx)");
  await showTab(page, 'Figure 1');
  await expect(overlay).not.toHaveAttribute('data-blocking-input', 'true', { timeout: 20_000 });
  await runLine(page, "close('all');");
});
//=============================================================================
