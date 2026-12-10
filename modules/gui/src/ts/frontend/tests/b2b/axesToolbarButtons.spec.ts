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
// The buttons of an axes toolbar and the exploration tools of the figure toolbar,
// clicked with the real mouse; the engine state is read back after each click.
//=============================================================================
async function expectEngine(page: Page, expression: string) {
  await expect
    .poll(async () => (await engineValue(page, `double(${expression})`))[0], { timeout: 20_000 })
    .toBe(1);
  await showTab(page, 'Figure 1');
}
//=============================================================================
// Shows the toolbar of the axes: the pointer goes over the middle of the drawing.
async function hoverAxes(page: Page) {
  await showTab(page, 'Figure 1');
  const drawing = page.locator('.figure-panel__canvas').first();
  await expect(drawing).toBeVisible({ timeout: 30_000 });
  const box = (await drawing.boundingBox())!;
  await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
  const bar = page.locator('.figure-axes-toolbar');
  await expect(bar).toBeVisible({ timeout: 20_000 });
  return bar;
}
//=============================================================================
test('axes toolbar: a button of the user runs its callback, a mode button its mode', async ({
  page,
}) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    [
      "close('all'); f = figure(); ax = axes(f); plot(ax, 1:10);",
      "tb = axtoolbar(ax, {'pan', 'restoreview'});",
      "s = axtoolbarbtn(tb, 'state', 'Tooltip', 'Grid', 'Icon', 'datacursor',",
      "'ValueChangedFcn', @(src, event) grid(event.Axes, char(src.Value)));",
    ].join(' ')
  );
  let bar = await hoverAxes(page);
  // the newest button comes first, then the modes axtoolbar made
  const buttons = bar.locator('.figure-axes-toolbar__button');
  await expect(buttons).toHaveCount(3);
  await expect(buttons.nth(0)).toHaveAttribute('title', 'Grid');
  await expect(buttons.nth(0)).toHaveAttribute('aria-pressed', 'false');
  await buttons.nth(0).click();
  await expectEngine(page, 'strcmp(s.Value, "on") && strcmp(ax.XGrid, "on")');
  bar = await hoverAxes(page);
  await expect(bar.locator('.figure-axes-toolbar__button').nth(0)).toHaveAttribute(
    'aria-pressed',
    'true'
  );
  // the pan button of axtoolbar turns the pan mode of the figure on
  await bar.locator('[data-button="pan"]').click();
  await expectEngine(page, 'strcmp(pan(f).Enable, "on")');
  await runLine(page, "close('all');");
});
//=============================================================================
test('figure toolbar: the exploration tools turn the modes and follow them', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    "close('all'); f = figure(); ax = axes(f); plot(ax, 1:10); addToolbarExplorationButtons(f);"
  );
  await showTab(page, 'Figure 1');
  const tools = page.locator('.figure-toolbar button');
  await expect(tools).toHaveCount(6, { timeout: 30_000 });
  // zoom out, second from the left
  await tools.nth(1).click();
  await expectEngine(page, 'strcmp(zoom(f).Enable, "on") && strcmp(zoom(f).Direction, "out")');
  await expect(tools.nth(1)).toHaveAttribute('aria-pressed', 'true');
  // a mode set from the command line shows in the tools
  await runLine(page, 'pan(f, "on");');
  await showTab(page, 'Figure 1');
  await expect(tools.nth(2)).toHaveAttribute('aria-pressed', 'true', { timeout: 20_000 });
  await expect(tools.nth(1)).toHaveAttribute('aria-pressed', 'false');
  await tools.nth(2).click();
  await expectEngine(page, 'strcmp(pan(f).Enable, "off")');
  await runLine(page, 'removeToolbarExplorationButtons(f);');
  await showTab(page, 'Figure 1');
  await expect(tools).toHaveCount(0, { timeout: 20_000 });
  await runLine(page, "close('all');");
});
//=============================================================================
