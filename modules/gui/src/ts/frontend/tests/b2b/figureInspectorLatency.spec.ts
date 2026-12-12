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
// A value typed in the property inspector shows in its field, read back from the engine,
// within 150 ms.
//=============================================================================
function median(values: number[]): number {
  const sorted = [...values].sort((a, b) => a - b);
  return sorted[Math.floor(sorted.length / 2)];
}
//=============================================================================
test('the property inspector shows an edited value within 150 ms', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    "close('all'); f = figure(); ax = axes(f); " +
      'plot(ax, 1:1000, sin((1:1000) / 50)); inspect(ax);'
  );
  await showTab(page, 'Figure 1');
  const inspector = page.locator('.figure-inspector').first();
  if (!(await inspector.isVisible())) {
    await page.getByRole('button', { name: 'Properties', exact: true }).first().click();
  }
  await expect(inspector).toBeVisible({ timeout: 30_000 });
  const field = inspector.getByLabel('LineWidth', { exact: true });
  await expect(field).toBeVisible({ timeout: 30_000 });
  const samples: number[] = [];
  for (let k = 0; k < 8; k++) {
    const value = String(1 + (k % 2) * 1.5);
    await field.fill(value);
    const elapsed = await field.evaluate(async (input: HTMLInputElement, wanted: string) => {
      const start = performance.now();
      input.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }));
      // the field first shows the value it had, then the one the engine reads back
      while (performance.now() - start < 5000) {
        await new Promise((resolve) => setTimeout(resolve, 2));
        if (Number(input.value) === Number(wanted) && document.activeElement !== input) {
          return performance.now() - start;
        }
      }
      return Number.POSITIVE_INFINITY;
    }, value);
    samples.push(elapsed);
    await page.waitForTimeout(300);
  }
  const typical = median(samples);
  console.log(
    `inspector edit: median ${typical.toFixed(1)} ms (${samples
      .map((s) => s.toFixed(0))
      .join(', ')})`
  );
  expect(typical).toBeLessThanOrEqual(150);
  await runLine(page, "close('all');");
});
//=============================================================================
