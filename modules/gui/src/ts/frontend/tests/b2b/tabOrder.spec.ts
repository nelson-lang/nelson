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
import { runLine, showTab } from './helpers';
//=============================================================================
// Tab goes through the controls of a figure in the order the engine gives: the first
// created first, the inside of a container after it, an inactive control left out.
//=============================================================================
async function focusedText(page: Page): Promise<string> {
  return page.evaluate(() => {
    const el = document.activeElement as HTMLInputElement | HTMLButtonElement | null;
    if (!el) return '';
    return el instanceof HTMLInputElement ? el.value : (el.textContent ?? '');
  });
}
async function tabOrder(page: Page, first: string, count: number): Promise<string[]> {
  const figure = page.locator('.figure-panel').first();
  await figure.locator(`input[value="${first}"]`).focus();
  const order = [await focusedText(page)];
  for (let k = 1; k < count; k++) {
    await page.keyboard.press('Tab');
    order.push(await focusedText(page));
  }
  return order;
}
//=============================================================================
test('tab order of the controls of a figure', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    [
      "close('all'); f = figure();",
      "a = uicontrol(f, 'Style', 'edit', 'String', 'A', 'Position', [20 20 80 24]);",
      "p = uipanel(f, 'Position', [0.3 0.1 0.3 0.3]);",
      "b = uicontrol(p, 'Style', 'edit', 'String', 'B', 'Position', [10 10 80 24]);",
      "c = uicontrol(f, 'Style', 'edit', 'String', 'C', 'Position', [320 20 80 24]);",
      "d = uicontrol(f, 'Style', 'edit', 'String', 'D', 'Position', [420 20 80 24]); drawnow();",
    ].join(' ')
  );
  await showTab(page, 'Figure 1');
  const figure = page.locator('.figure-panel').first();
  await expect(figure.locator('input[value="D"]')).toBeVisible({ timeout: 30_000 });
  expect(await tabOrder(page, 'A', 4)).toEqual(['A', 'B', 'C', 'D']);
  // an inactive control is left out
  await runLine(page, "c.Enable = 'inactive'; drawnow();");
  await showTab(page, 'Figure 1');
  await expect(figure.locator('input[value="C"]')).toHaveAttribute('tabindex', '-1');
  expect(await tabOrder(page, 'A', 3)).toEqual(['A', 'B', 'D']);
  // a new order of the children is a new tab order
  await runLine(page, "c.Enable = 'on'; f.Children = f.Children([end, 1:end-1]); drawnow();");
  await showTab(page, 'Figure 1');
  await expect(figure.locator('input[value="C"]')).not.toHaveAttribute('tabindex', '-1');
  await expect
    .poll(() =>
      figure
        .locator('input[data-control-handle]')
        .evaluateAll((els) => els.map((el) => (el as HTMLInputElement).value))
    )
    .toEqual(['B', 'C', 'D', 'A']);
  expect(await tabOrder(page, 'B', 4)).toEqual(['B', 'C', 'D', 'A']);
  await runLine(page, "close('all');");
});
//=============================================================================
