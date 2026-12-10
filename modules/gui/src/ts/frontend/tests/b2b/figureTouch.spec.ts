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
import { engineValue, runLine, showTab } from './helpers';
//=============================================================================
// One finger pans a figure in pan mode; a trackpad pinch (Control and the wheel) zooms
// the figure, not the page.
//=============================================================================
test('one-finger pan and trackpad pinch on a figure', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    "close('all'); f = figure('Position', [100 100 560 420]); " +
      "ax = axes(f, 'XLim', [0 10], 'YLim', [0 10]); plot(ax, 0:10); " +
      "xlim(ax, [0 10]); ylim(ax, [0 10]); pan(f, 'on'); drawnow();"
  );
  await showTab(page, 'Figure 1');
  const panLayer = page.locator('.figure-panel__pan').first();
  await expect(panLayer).toBeVisible({ timeout: 30_000 });
  const box = (await panLayer.boundingBox())!;
  const cdp = await page.context().newCDPSession(page);
  const at = (fx: number) => ({
    x: Math.round(box.x + box.width * fx),
    y: Math.round(box.y + box.height * 0.5),
  });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [at(0.4)] });
  for (let k = 1; k <= 10; k++) {
    await cdp.send('Input.dispatchTouchEvent', {
      type: 'touchMove',
      touchPoints: [at(0.4 + k * 0.02)],
    });
    await page.waitForTimeout(20);
  }
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  // dragged to the right: the limits go left
  await expect
    .poll(async () => (await engineValue(page, 'ax.XLim'))[0], { timeout: 20_000 })
    .toBeLessThan(-0.5);
  const panned = await engineValue(page, 'ax.XLim');
  // a pinch over the axes zooms the figure in, the page keeps its size
  await runLine(page, "pan(f, 'off');");
  await showTab(page, 'Figure 1');
  const canvas = page.locator('.figure-panel__canvas canvas').first();
  const area = (await canvas.boundingBox())!;
  await page.evaluate(() => {
    const counted = window as unknown as { __pageZooms: number };
    counted.__pageZooms = 0;
    window.addEventListener('nelson:font-zoom', () => counted.__pageZooms++);
  });
  await page.mouse.move(area.x + area.width * 0.5, area.y + area.height * 0.5);
  await page.keyboard.down('Control');
  for (let k = 0; k < 6; k++) {
    await page.mouse.wheel(0, -20);
    await page.waitForTimeout(30);
  }
  await page.keyboard.up('Control');
  await expect
    .poll(
      async () => {
        const limits = await engineValue(page, 'ax.XLim');
        return limits[1] - limits[0];
      },
      { timeout: 20_000 }
    )
    .toBeLessThan(panned[1] - panned[0] - 0.5);
  const pageZooms = await page.evaluate(
    () => (window as unknown as { __pageZooms: number }).__pageZooms
  );
  expect(pageZooms).toBe(0);
  await runLine(page, "close('all');");
});
//=============================================================================
