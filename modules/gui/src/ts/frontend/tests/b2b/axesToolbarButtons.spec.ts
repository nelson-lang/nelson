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
test('axes toolbar: SelectionChangedFcn hears a click on a mode button and on export', async ({
  page,
}) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    [
      "close('all'); f = figure(); ax = axes(f); plot(ax, 1:10);",
      "tb = axtoolbar(ax, {'export', 'pan'}); picked = {};",
      "tb.SelectionChangedFcn = @(src, event) assignin('base', 'picked', [evalin('base', 'picked'), {event.Selection.Tag}]);",
    ].join(' ')
  );
  let bar = await hoverAxes(page);
  // the mode runs in the page and the engine hears the selection
  await bar.locator('[data-button="pan"]').click();
  await expectEngine(page, 'strcmp(pan(f).Enable, "on") && isequal(picked, {"pan"})');
  // the export dropdown opens the export menu of the window
  bar = await hoverAxes(page);
  await bar.locator('[data-button="export"]').click();
  await expectEngine(page, 'isequal(picked, {"pan", "export"})');
  await page.keyboard.press('Escape');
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
test('rotate mode: RotateStyle box turns the outline, the view follows on release', async ({
  page,
}) => {
  test.setTimeout(300_000);
  let views = 0;
  page.on('websocket', (socket) => {
    socket.on('framesent', (event) => {
      const payload = event.payload;
      const text = typeof payload === 'string' ? payload : payload.toString('latin1');
      if (text.includes('figure.setView')) views += 1;
    });
  });
  await page.goto('/');
  await runLine(
    page,
    [
      "close('all'); f = figure(); ax = axes(f); surf(ax, peaks(20)); view(ax, -37.5, 30);",
      "r = rotate3d(f); r.RotateStyle = 'box'; r.Enable = 'on';",
    ].join(' ')
  );
  await showTab(page, 'Figure 1');
  const drawing = page.locator('.figure-panel__canvas').first();
  await expect(drawing).toBeVisible({ timeout: 30_000 });
  const box = (await drawing.boundingBox())!;
  const [x, y] = [box.x + box.width / 2, box.y + box.height / 2];
  await page.mouse.move(x, y);
  await page.mouse.down();
  await page.mouse.move(x + 30, y + 10, { steps: 5 });
  await page.mouse.move(x + 60, y + 20, { steps: 5 });
  // the twelve edges of the plot box turn; the engine view waits
  const outline = page.locator('.figure-rotate-box line');
  await expect(outline).toHaveCount(12);
  await page.waitForTimeout(300);
  expect(views).toBe(0);
  await page.mouse.up();
  await expect(outline).toHaveCount(0);
  await expect.poll(() => views).toBe(1);
  await expectEngine(page, 'abs(ax.View(1) - (-67.5)) < 1 && abs(ax.View(2) - 50) < 1');
  await runLine(page, "close('all');");
});
//=============================================================================
test('pan mode: a drag in one axes moves the axes linkaxes ties to it', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    [
      "close('all'); f = figure(); a1 = subplot(1, 2, 1); plot(a1, 0:10, 0:10);",
      "a2 = subplot(1, 2, 2); plot(a2, 0:10, (0:10) .^ 2); linkaxes([a1 a2], 'x'); pan(f, 'on');",
    ].join(' ')
  );
  await showTab(page, 'Figure 1');
  const drawing = page.locator('.figure-panel__canvas').first();
  await expect(drawing).toBeVisible({ timeout: 30_000 });
  const box = (await drawing.boundingBox())!;
  // the middle of the left axes
  const [x, y] = [box.x + box.width * 0.3, box.y + box.height / 2];
  await page.mouse.move(x, y);
  await page.mouse.down();
  await page.mouse.move(x + 40, y, { steps: 8 });
  await page.mouse.up();
  await expectEngine(page, 'a1.XLim(1) < 0 && isequal(a1.XLim, a2.XLim)');
  await runLine(page, "close('all');");
});
//=============================================================================
test('figure keys: P turns the pan mode on, unless a key callback of the user takes it', async ({
  page,
}) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, "close('all'); f = figure(); ax = axes(f); plot(ax, 1:10); keys = 0;");
  await showTab(page, 'Figure 1');
  const panel = page.locator('.figure-panel').first();
  await expect(page.locator('.figure-panel__canvas').first()).toBeVisible({ timeout: 30_000 });
  await panel.focus();
  await page.keyboard.press('p');
  await expectEngine(page, 'strcmp(pan(f).Enable, "on")');
  await runLine(
    page,
    "pan(f, 'off'); f.WindowKeyPressFcn = @(src, event) assignin('base', 'keys', evalin('base', 'keys') + 1);"
  );
  await showTab(page, 'Figure 1');
  await panel.focus();
  await page.keyboard.press('p');
  await expectEngine(page, 'keys == 1');
  await expectEngine(page, 'strcmp(pan(f).Enable, "off")');
  await runLine(page, "close('all');");
});
//=============================================================================
