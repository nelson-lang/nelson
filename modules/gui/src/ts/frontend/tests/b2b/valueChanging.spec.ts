//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, test, type Locator, type Page } from '@playwright/test';
import { engineValue, runLine, showTab } from './helpers';
//=============================================================================
// A slider dragged by the user: ValueChangingFcn while the thumb moves, Value and the
// settled callback once it is let go.
//=============================================================================
async function expectEngine(page: Page, expression: string) {
  await expect
    .poll(async () => (await engineValue(page, `double(${expression})`))[0], { timeout: 20_000 })
    .toBe(1);
}
async function drag(
  page: Page,
  slider: Locator,
  from: number,
  to: number,
  hold?: () => Promise<void>
) {
  const box = (await slider.boundingBox())!;
  const y = box.y + box.height / 2;
  await page.mouse.move(box.x + box.width * from, y);
  await page.mouse.down();
  for (let k = 1; k <= 8; k++) {
    await page.mouse.move(box.x + box.width * (from + ((to - from) * k) / 8), y);
  }
  if (hold) await hold();
  await page.mouse.up();
}
//=============================================================================
test('slider: live value while dragged, settled value on release', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await page.getByRole('tab', { name: 'Command Window', exact: true }).click();
  await expect(page.locator('.console-host').first()).toContainText('connected: engine', {
    timeout: 60_000,
  });
  await runLine(
    page,
    [
      "vc_fig = uifigure('Name', 'Value changing', 'Position', [100 100 520 260]);",
      "vc_s = uislider(vc_fig, 'Position', [40 160 400 3], 'Limits', [0 100], 'Value', 0);",
      "vc_l = uilabel(vc_fig, 'Position', [40 200 400 30], 'Text', 'none');",
      // the live value and Value at that moment, shown in the figure
      "vc_s.ValueChangingFcn = @(src, event) set(vc_l, 'Text', sprintf('live %g value %g ', event.Value, src.Value));",
      "vc_s.ValueChangedFcn = @(src, event) set(src, 'Tag', 'settled');",
      "vc_u = uicontrol(vc_fig, 'Style', 'slider', 'Position', [40 60 400 20], 'UserData', 0);",
      "vc_u.Callback = @(src, event) set(src, 'UserData', src.UserData + 1);",
      'drawnow();',
    ].join(' ')
  );
  const figure = page.locator('.figure-panel').first();
  const live = figure.locator('input[type="range"][aria-label="Slider"]');
  await expect(live).toBeVisible({ timeout: 30_000 });
  await drag(page, live, 0.1, 0.7, async () => {
    // the callback runs while the thumb moves; Value waits for the release
    await expect(figure).toContainText(/live \d+(\.\d+)? value 0 /, { timeout: 20_000 });
  });
  await expectEngine(page, "strcmp(vc_s.Tag, 'settled') && vc_s.Value > 50 && vc_s.Value < 90");
  // the slider of a uicontrol runs its Callback once, when the thumb is let go
  await showTab(page, 'Value changing');
  const plain = figure.locator('input[type="range"]').nth(1);
  await drag(page, plain, 0.2, 0.8);
  await expectEngine(page, 'vc_u.UserData == 1 && vc_u.Value > 0.5');
  await runLine(page, 'delete(vc_fig);');
});
//=============================================================================
