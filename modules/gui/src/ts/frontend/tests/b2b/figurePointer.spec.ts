//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, test } from '@playwright/test';
import { runLine, showTab } from './helpers';
//=============================================================================
// The Pointer of a figure is the cursor over its window; a mode shows its own over it.
//=============================================================================
test('figure pointer and mode cursors', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, "close('all'); f = figure(); plot(1:10); f.Pointer = 'hand'; drawnow();");
  await showTab(page, 'Figure 1');
  const canvas = page.locator('.figure-panel__canvas').first();
  await expect(canvas).toHaveCSS('cursor', 'pointer', { timeout: 30_000 });
  await runLine(page, "f.Pointer = 'watch'; drawnow();");
  await showTab(page, 'Figure 1');
  await expect(canvas).toHaveCSS('cursor', 'wait', { timeout: 20_000 });
  // a shape of the user
  await runLine(
    page,
    "s = NaN(16); s(8, :) = 1; s(:, 8) = 2; set(f, 'PointerShapeCData', s, 'PointerShapeHotSpot', [8 8], 'Pointer', 'custom'); drawnow();"
  );
  await showTab(page, 'Figure 1');
  await expect
    .poll(() => canvas.evaluate((el) => getComputedStyle(el).cursor), { timeout: 20_000 })
    .toMatch(/image-set\(url\("data:image\/svg\+xml,.*\) 2(x|dppx)\) 7 7, default$/);
  await runLine(page, "f.Pointer = 'arrow'; drawnow();");
  await showTab(page, 'Figure 1');
  await expect(canvas).toHaveCSS('cursor', 'auto', { timeout: 20_000 });
  // zoom in and zoom out
  await runLine(page, "zoom(f, 'on'); drawnow();");
  await showTab(page, 'Figure 1');
  const zoomLayer = page.locator('.figure-panel__zoom').first();
  await expect(zoomLayer).toHaveCSS('cursor', 'zoom-in', { timeout: 20_000 });
  await runLine(page, "zoom(f, 'outmode'); drawnow();");
  await showTab(page, 'Figure 1');
  await expect(zoomLayer).toHaveCSS('cursor', 'zoom-out', { timeout: 20_000 });
  await runLine(page, "zoom(f, 'off'); close('all');");
});
//=============================================================================
