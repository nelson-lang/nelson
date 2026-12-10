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
// The targets of the interactions: the engine follows the pointer within 100 ms, a step
// of a local pan paints within a frame at 60 frames a second.
//=============================================================================
function median(values: number[]): number {
  const sorted = [...values].sort((a, b) => a - b);
  return sorted[Math.floor(sorted.length / 2)];
}
//=============================================================================
test('the engine follows the pointer, a local pan paints within a frame', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    "close('all'); f = figure('Position', [100 100 560 420]); " +
      "ax = axes(f, 'XLim', [0 1], 'YLim', [0 1]); hold(ax, 'on'); " +
      "m = plot(ax, 0.5, 0.5, 'o'); " +
      "f.WindowButtonMotionFcn = @(s, e) set(m, 'XData', ax.CurrentPoint(1, 1), " +
      "'YData', ax.CurrentPoint(1, 2)); drawnow();"
  );
  await showTab(page, 'Figure 1');
  const canvas = page.locator('.figure-panel__canvas').first();
  await expect(canvas).toBeVisible({ timeout: 30_000 });
  const box = (await canvas.boundingBox())!;
  await page.evaluate(() => window.__nelsonResetFigureInputLatency?.());
  for (let k = 0; k < 40; k++) {
    await page.mouse.move(box.x + box.width * (0.3 + k * 0.01), box.y + box.height * 0.5);
    await page.waitForTimeout(30);
  }
  await expect
    .poll(async () => page.evaluate(() => window.__nelsonFigureInputLatency?.count ?? 0), {
      timeout: 20_000,
    })
    .toBeGreaterThanOrEqual(10);
  const samples = await page.evaluate(() => window.__nelsonFigureInputLatency?.samples ?? []);
  const follow = median(samples);
  console.log(`engine follow: median ${follow.toFixed(1)} ms over ${samples.length} frames`);
  expect(follow).toBeLessThanOrEqual(100);
  // a pan held in the page: each step paints the last frame from the view of the page
  await runLine(page, "f.WindowButtonMotionFcn = ''; plot(ax, rand(1, 2e4)); pan(f, 'on');");
  await showTab(page, 'Figure 1');
  const panLayer = page.locator('.figure-panel__pan').first();
  await expect(panLayer).toBeVisible({ timeout: 20_000 });
  const pan = (await panLayer.boundingBox())!;
  await page.evaluate(() => {
    window.__nelsonFigureCanvasProfileEnabled = true;
    window.__nelsonResetFigureCanvasProfile?.();
  });
  await page.mouse.move(pan.x + pan.width * 0.5, pan.y + pan.height * 0.5);
  await page.mouse.down();
  for (let k = 0; k < 30; k++) {
    await page.mouse.move(pan.x + pan.width * (0.5 + k * 0.005), pan.y + pan.height * 0.5);
    await page.waitForTimeout(16);
  }
  await page.mouse.up();
  const profile = await page.evaluate(() => window.__nelsonGetFigureCanvasProfile?.());
  const paints = profile?.paintCalls ?? 0;
  expect(paints).toBeGreaterThan(0);
  const perPaint = (profile?.paintMs ?? 0) / paints;
  console.log(`local pan: ${paints} paints, ${perPaint.toFixed(2)} ms a paint`);
  expect(perPaint).toBeLessThan(1000 / 60);
  await page.evaluate(() => {
    window.__nelsonFigureCanvasProfileEnabled = false;
  });
  await runLine(page, "close('all');");
});
//=============================================================================
