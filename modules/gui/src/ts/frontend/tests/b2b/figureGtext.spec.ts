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
// gtext waits for the mouse in the window: one click per text, placed where clicked.
//=============================================================================
async function expectEngine(page: Page, expression: string) {
  await expect
    .poll(async () => (await engineValue(page, `double(${expression})`))[0], { timeout: 20_000 })
    .toBe(1);
}
//=============================================================================
test('gtext places one text per click', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    "close('all'); f = figure(); ax = axes(f, 'XLim', [0 10], 'YLim', [0 10]); drawnow();"
  );
  await runLine(page, "h = gtext({'left', 'right'}, 'Color', 'r');", false);
  await showTab(page, 'Figure 1');
  const overlay = page.locator('.figure-panel__overlay').first();
  const canvas = page.locator('.figure-panel__canvas').first();
  await expect(overlay).toHaveAttribute('data-blocking-input', 'true', { timeout: 20_000 });
  await expect(canvas).toHaveCSS('cursor', 'crosshair');
  const stage = (await canvas.boundingBox())!;
  await page.mouse.click(stage.x + stage.width * 0.35, stage.y + stage.height * 0.5);
  // the second text waits for its own click: a click before that wait starts is not taken
  await expect
    .poll(
      async () => {
        await page.mouse.click(stage.x + stage.width * 0.65, stage.y + stage.height * 0.4);
        await page.waitForTimeout(1_000);
        return (await page.locator('.statusbar').innerText()).trim();
      },
      { timeout: 30_000 }
    )
    .toMatch(/Ready$/);
  await expectEngine(page, "exist('h', 'var') && numel(h) == 2");
  await expectEngine(page, "strcmp(h(1).String, 'left') && strcmp(h(2).String, 'right')");
  // left of right, the second one higher, both in the axes and red
  await expectEngine(
    page,
    'h(1).Position(1) < h(2).Position(1) && h(1).Position(2) < h(2).Position(2)'
  );
  await expectEngine(page, 'all(h(1).Position(1:2) > 0 & h(1).Position(1:2) < 10)');
  await expectEngine(page, 'isequal(h(2).Color, [1 0 0]) && isequal(h(1).Parent, ax)');
  await showTab(page, 'Figure 1');
  await expect(overlay).not.toHaveAttribute('data-blocking-input', 'true', { timeout: 20_000 });
  await runLine(page, "close('all');");
});
//=============================================================================
