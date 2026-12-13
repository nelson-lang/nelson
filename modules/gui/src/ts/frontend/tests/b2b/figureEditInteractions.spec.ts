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
// Plot edit, brushing and data tips driven with the real mouse and keyboard on the
// figure page; the engine state is read back after each gesture.
//=============================================================================
interface Stage {
  drawing: Locator;
  width: number;
  height: number;
}
//=============================================================================
// Fronts the figure and reads the size of the figure the page draws, in the pixels
// the engine places objects and projects points in; the layer of the mode covers it.
async function showFigure(page: Page, layer: string): Promise<Stage> {
  await showTab(page, 'Figure 1');
  const drawing = page.locator(layer).first();
  await expect(drawing).toBeVisible({ timeout: 30_000 });
  await page.waitForTimeout(500);
  await runLine(page, 'drawnow();');
  await showTab(page, 'Figure 1');
  await expect(drawing).toBeVisible();
  const [width, height] = await drawing.evaluate((element) => [
    (element as HTMLElement).offsetWidth,
    (element as HTMLElement).offsetHeight,
  ]);
  return { drawing, width, height };
}
//=============================================================================
// The page point of a point in figure pixels from the bottom left.
async function pagePoint(stage: Stage, x: number, y: number): Promise<[number, number]> {
  const box = (await stage.drawing.boundingBox())!;
  return [box.x + (x / stage.width) * box.width, box.y + (1 - y / stage.height) * box.height];
}
//=============================================================================
// The page point of a data point of the axes ax.
async function dataPoint(page: Page, stage: Stage, x: number, y: number) {
  await runLine(
    page,
    `[b2bX, b2bY] = nelson.graphics.internal.dataToFigurePixels(ax, ${x}, ${y});`
  );
  const [px, py] = await engineValue(page, '[b2bX b2bY]');
  await showTab(page, 'Figure 1');
  return pagePoint(stage, px, py);
}
//=============================================================================
// The keys go to the figure panel; reading the engine leaves the focus in the console.
async function pressOnFigure(page: Page, key: string) {
  await showTab(page, 'Figure 1');
  await page.locator('.figure-panel').first().focus();
  await page.keyboard.press(key);
}
//=============================================================================
async function click(page: Page, point: [number, number], modifiers: ('Shift' | 'Control')[] = []) {
  for (const key of modifiers) await page.keyboard.down(key);
  await page.mouse.click(point[0], point[1]);
  for (const key of modifiers) await page.keyboard.up(key);
  await expect(page.locator('.statusbar')).toHaveText(/Ready$/, { timeout: 30_000 });
}
//=============================================================================
async function drag(page: Page, from: [number, number], to: [number, number], shift = false) {
  if (shift) await page.keyboard.down('Shift');
  await page.mouse.move(from[0], from[1]);
  await page.mouse.down();
  for (let step = 1; step <= 10; step++) {
    await page.mouse.move(
      from[0] + ((to[0] - from[0]) * step) / 10,
      from[1] + ((to[1] - from[1]) * step) / 10
    );
    await page.waitForTimeout(16);
  }
  await page.mouse.up();
  if (shift) await page.keyboard.up('Shift');
  await expect(page.locator('.statusbar')).toHaveText(/Ready$/, { timeout: 30_000 });
}
//=============================================================================
// 1 when the expression is true in the engine.
async function engineTrue(page: Page, expression: string): Promise<boolean> {
  const [value] = await engineValue(page, `double(${expression})`);
  return value === 1;
}
//=============================================================================
async function expectEngine(page: Page, expression: string) {
  await expect.poll(() => engineTrue(page, expression), { timeout: 20_000 }).toBe(true);
  await showTab(page, 'Figure 1');
}
//=============================================================================
const TWO_LINES = [
  "close('all'); f = figure(); ax = axes(f, 'XLim', [0 10], 'YLim', [0 10]); hold(ax, 'on');",
  'h1 = line(ax, [2 4], [2 4], "LineWidth", 3); h2 = line(ax, [6 8], [6 8], "LineWidth", 3);',
].join(' ');
//=============================================================================
test('plot edit: click, Shift, box, delete and the Edit Plot button', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, TWO_LINES);
  await runLine(page, 'plotedit(f, "on");');
  const stage = await showFigure(page, '.figure-panel__edit');
  await expect(page.locator('.figure-workspace-edit')).toHaveAttribute('aria-pressed', 'true');
  // plotedit on selects the current axes
  await expectEngine(page, 'strcmp(ax.Selected, "on")');

  // a click on a line selects it alone
  await click(page, await dataPoint(page, stage, 3, 3));
  await expectEngine(page, 'strcmp(h1.Selected, "on") && strcmp(ax.Selected, "off")');
  await expectEngine(page, 'isequal(f.CurrentObject, h1)');
  // Shift adds the other line, then takes it away
  await click(page, await dataPoint(page, stage, 7, 7), ['Shift']);
  await expectEngine(page, 'strcmp(h1.Selected, "on") && strcmp(h2.Selected, "on")');
  await click(page, await dataPoint(page, stage, 7, 7), ['Shift']);
  await expectEngine(page, 'strcmp(h1.Selected, "on") && strcmp(h2.Selected, "off")');
  // a click on the figure background clears the selection
  await click(page, await pagePoint(stage, 4, 4));
  await expectEngine(page, 'isempty(findall(f, "Selected", "on"))');
  // a box around the second line selects it
  await drag(page, await dataPoint(page, stage, 5, 5), await dataPoint(page, stage, 9, 9));
  await expectEngine(page, 'strcmp(h2.Selected, "on") && strcmp(h1.Selected, "off")');
  // Delete deletes the selection
  await pressOnFigure(page, 'Delete');
  await expectEngine(page, '~isvalid(h2) && isvalid(h1)');

  // the Edit Plot button leaves the mode
  await page.locator('.figure-workspace-edit').click();
  await expectEngine(page, '~plotedit(f, "isactive")');
  await page.locator('.figure-workspace-edit').click();
  await expectEngine(page, 'plotedit(f, "isactive")');
  await runLine(page, "close('all');");
});
//=============================================================================
test('plot edit: drag a line, undo, double click for properties', async ({ page }) => {
  test.setTimeout(300_000);
  // the steps of a chart drag the page sends while the button is held
  const steps: string[] = [];
  page.on('websocket', (socket) => {
    socket.on('framesent', (event) => {
      const payload = event.payload;
      const text = typeof payload === 'string' ? payload : payload.toString('latin1');
      if (text.includes('\\"item\\":\\"drag\\"') || text.includes('"item":"drag"'))
        steps.push(text);
    });
  });
  await page.goto('/');
  await runLine(page, TWO_LINES);
  await runLine(page, 'plotedit(f, "on");');
  const stage = await showFigure(page, '.figure-panel__edit');
  // a drag from a line moves it live by as much in data units, then selects it
  const from = await dataPoint(page, stage, 3, 3);
  const to = await dataPoint(page, stage, 4, 1);
  await page.mouse.move(from[0], from[1]);
  await page.mouse.down();
  for (let step = 1; step <= 10; step++) {
    await page.mouse.move(
      from[0] + ((to[0] - from[0]) * step) / 10,
      from[1] + ((to[1] - from[1]) * step) / 10
    );
    await page.waitForTimeout(30);
  }
  await expect.poll(() => steps.length).toBeGreaterThan(0);
  // no dashed box over a chart taken
  await expect(page.locator('.figure-panel__editband')).toHaveCount(0);
  await page.mouse.up();
  await expect.poll(() => steps.some((text) => text.includes('done'))).toBe(true);
  await expectEngine(
    page,
    'max(abs(h1.XData - [3 5])) < 0.05 && max(abs(h1.YData - [0 2])) < 0.05'
  );
  await expectEngine(page, 'strcmp(h1.Selected, "on") && isequal(h2.XData, [6 8])');
  // undo puts it back
  await pressOnFigure(page, 'Control+z');
  await expectEngine(page, 'isequal(h1.XData, [2 4]) && isequal(h1.YData, [2 4])');
  // a double click on the other line shows its properties
  await page.mouse.dblclick(...(await dataPoint(page, stage, 7, 7)));
  await expectEngine(page, 'strcmp(h2.Selected, "on") && strcmp(h1.Selected, "off")');
  await expect(page.locator('.figure-inspector').first()).toBeVisible({ timeout: 20_000 });
  await runLine(page, "close('all');");
});
//=============================================================================
test('plot edit: copy, cut, paste and undo of a deletion from the keyboard', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, TWO_LINES);
  await runLine(page, 'plotedit(f, "on");');
  const stage = await showFigure(page, '.figure-panel__edit');
  await click(page, await dataPoint(page, stage, 3, 3));
  await expectEngine(page, 'strcmp(h1.Selected, "on")');
  // Ctrl+C then Ctrl+V pastes a copy in the axes, selected
  await pressOnFigure(page, 'Control+c');
  await pressOnFigure(page, 'Control+v');
  await expectEngine(page, 'numel(findall(ax, "Type", "line")) == 3 && strcmp(h1.Selected, "off")');
  // Ctrl+Z takes the paste away
  await pressOnFigure(page, 'Control+z');
  await expectEngine(page, 'numel(findall(ax, "Type", "line")) == 2');
  // Delete, then Ctrl+Z puts the line back; Ctrl+X cuts it
  await click(page, await dataPoint(page, stage, 7, 7));
  await expectEngine(page, 'strcmp(h2.Selected, "on")');
  await pressOnFigure(page, 'Delete');
  await expectEngine(page, '~isvalid(h2)');
  await pressOnFigure(page, 'Control+z');
  await expectEngine(page, 'numel(findall(ax, "Type", "line")) == 2');
  await click(page, await dataPoint(page, stage, 7, 7));
  await pressOnFigure(page, 'Control+x');
  await expectEngine(page, 'numel(findall(ax, "Type", "line")) == 1');
  await runLine(page, "close('all');");
});
//=============================================================================
test('context menus: the editing menu and the ContextMenu of a line', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, TWO_LINES);
  await runLine(page, 'plotedit(f, "on");');
  const stage = await showFigure(page, '.figure-panel__edit');
  // a right click on a line selects it and opens its editing menu
  const onLine = await dataPoint(page, stage, 3, 3);
  await page.mouse.click(onLine[0], onLine[1], { button: 'right' });
  const menu = page.locator('.figure-menu-item');
  await expect(menu.filter({ hasText: /^Line Style/ })).toBeVisible();
  // one submenu at a time, the one under the pointer
  await expect(page.locator('.figure-submenu').getByText('6.0', { exact: true })).toBeHidden();
  await menu
    .filter({ hasText: /^Line Width/ })
    .first()
    .hover();
  await page.locator('.figure-submenu').getByText('6.0', { exact: true }).click();
  await expectEngine(
    page,
    'strcmp(h1.Selected, "on") && strcmp(ax.Selected, "off") && h1.LineWidth == 6 && h2.LineWidth == 3'
  );
  // the entry is an undo step
  await pressOnFigure(page, 'Control+z');
  await expectEngine(page, 'h1.LineWidth == 3');
  // Color… asks for the color in the page
  await page.mouse.click(onLine[0], onLine[1], { button: 'right' });
  await menu.getByText('Color…', { exact: true }).first().click();
  const colorDialog = page.getByRole('dialog', { name: 'Color', exact: true });
  await colorDialog.locator('input[type="color"]').fill('#ff0000');
  await colorDialog.getByRole('button', { name: 'OK', exact: true }).click();
  await expectEngine(page, 'isequal(h1.Color, [1 0 0])');
  // outside the mode, the ContextMenu of the line
  await runLine(
    page,
    'plotedit(f, "off"); clear lineItemRun; cm = uicontextmenu(f); uimenu(cm, "Text", ' +
      '"Line item", "MenuSelectedFcn", @(s, e) assignin(\'base\', \'lineItemRun\', 1)); ' +
      'h1.ContextMenu = cm;'
  );
  await showTab(page, 'Figure 1');
  await page.mouse.click(onLine[0], onLine[1], { button: 'right' });
  await menu.filter({ hasText: 'Line item' }).click();
  await expectEngine(page, 'exist("lineItemRun", "var") == 1');
  await runLine(page, "close('all');");
});
//=============================================================================
test('context menus: the submenus stay inside the window', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  // the axes cover the figure; their menu has three levels and a submenu taller than the window
  await runLine(
    page,
    "close('all'); clear b2bRun; f = figure(); ax = axes(f, 'Position', [0 0 1 1]); " +
      "cm = uicontextmenu(f); b2bDeep = uimenu(cm, 'Text', 'Deep'); " +
      "b2bTwo = uimenu(b2bDeep, 'Text', 'Level two'); b2bLong = uimenu(cm, 'Text', 'Long');"
  );
  await runLine(
    page,
    "for k = 1:6, uimenu(cm, 'Text', sprintf('Row %d', k)); uimenu(b2bTwo, 'Text', " +
      "sprintf('Third %d', k), 'MenuSelectedFcn', @(s, e) assignin('base', 'b2bRun', -k)); end; " +
      "for k = 1:60, uimenu(b2bLong, 'Text', sprintf('Entry %d', k), 'MenuSelectedFcn', " +
      "@(s, e) assignin('base', 'b2bRun', k)); end; ax.ContextMenu = cm; drawnow();"
  );
  const stage = await showFigure(page, '[data-figure-stage]');
  const view = page.viewportSize()!;
  const menu = page.locator('.figure-menu-item');
  const entry = (text: string) => menu.filter({ hasText: new RegExp(`^${text}`) }).first();
  const submenuOf = (text: string) => entry(text).locator('> .figure-submenu');
  const edges = (box: Locator) =>
    box.evaluate((element) => {
      const { left, top, right, bottom } = element.getBoundingClientRect();
      return { left, top, right, bottom };
    });
  const expectInWindow = async (box: Locator) => {
    const { left, top, right, bottom } = await edges(box);
    expect(Math.min(left, top)).toBeGreaterThanOrEqual(0);
    expect(right).toBeLessThanOrEqual(view.width + 0.5);
    expect(bottom).toBeLessThanOrEqual(view.height + 0.5);
  };
  // near the bottom, the long submenu takes the height of the window and scrolls
  const low = await pagePoint(stage, 40, 10);
  await page.mouse.click(low[0], low[1], { button: 'right' });
  await entry('Long').hover();
  await expectInWindow(submenuOf('Long'));
  expect(await submenuOf('Long').evaluate((box) => box.scrollHeight > box.clientHeight)).toBe(true);
  const menuWidth = await entry('Long').evaluate((row) => row.getBoundingClientRect().width);
  await submenuOf('Long').getByText('Entry 60', { exact: true }).click();
  await expectEngine(page, 'b2bRun == 60');
  // near the right edge, the second level opens to the left and the third one too
  const right = await pagePoint(stage, stage.width - 8, stage.height / 2);
  await page.mouse.click(right[0], right[1], { button: 'right' });
  await entry('Deep').hover();
  await expectInWindow(submenuOf('Deep'));
  await entry('Level two').hover();
  await expectInWindow(submenuOf('Level two'));
  expect((await edges(submenuOf('Level two'))).right).toBeLessThan(
    (await edges(submenuOf('Deep'))).right
  );
  await submenuOf('Level two').getByText('Third 5', { exact: true }).click();
  await expectEngine(page, 'b2bRun == -5');
  // with room for the second level only, the third one covers the first menu and takes the clicks
  await page.mouse.click(view.width - 2.5 * menuWidth, right[1], { button: 'right' });
  await entry('Deep').hover();
  await entry('Level two').hover();
  await expectInWindow(submenuOf('Level two'));
  expect((await edges(submenuOf('Level two'))).left).toBeLessThan(
    (await edges(entry('Row 6'))).right
  );
  await submenuOf('Level two').getByText('Third 6', { exact: true }).click();
  await expectEngine(page, 'b2bRun == -6');
  await runLine(page, "close('all');");
});
//=============================================================================
test('context menus: a menu taller than its room scrolls and keeps its submenus', async ({
  page,
}) => {
  test.setTimeout(300_000);
  await page.goto('/');
  // a context menu and a menu of the menu bar, both taller than the window and ended by a submenu
  await runLine(
    page,
    "close('all'); clear b2bRun; f = figure(); ax = axes(f, 'Position', [0 0 1 1]); " +
      "cm = uicontextmenu(f); b2bBar = uimenu(f, 'Text', 'Tall');"
  );
  await runLine(
    page,
    "for k = 1:45, uimenu(cm, 'Text', sprintf('Row %d', k), 'MenuSelectedFcn', " +
      "@(s, e) assignin('base', 'b2bRun', k)); uimenu(b2bBar, 'Text', sprintf('Item %d', k), " +
      "'MenuSelectedFcn', @(s, e) assignin('base', 'b2bRun', 100 + k)); end;"
  );
  await runLine(
    page,
    "b2bLast = uimenu(cm, 'Text', 'Last'); b2bSub = uimenu(b2bBar, 'Text', 'Sub'); " +
      "for k = 1:45, uimenu(b2bLast, 'Text', sprintf('Leaf %d', k)); end; " +
      "b2bDeep = uimenu(b2bLast, 'Text', 'Deeper'); uimenu(b2bDeep, 'Text', 'Deepest', " +
      "'MenuSelectedFcn', @(s, e) assignin('base', 'b2bRun', -1)); uimenu(b2bSub, 'Text', " +
      "'Twig', 'MenuSelectedFcn', @(s, e) assignin('base', 'b2bRun', -2)); " +
      'ax.ContextMenu = cm; drawnow();'
  );
  const stage = await showFigure(page, '[data-figure-stage]');
  const view = page.viewportSize()!;
  const menu = page.locator('.figure-menu-item');
  const first = page.locator('.figure-menu-root');
  const entry = (text: string) => menu.filter({ hasText: new RegExp(`^${text}`) }).first();
  const submenuOf = (text: string) => entry(text).locator('> .figure-submenu');
  const expectScrollsInWindow = async (box: Locator) => {
    const { top, bottom, scrolls } = await box.evaluate((element) => {
      const edges = element.getBoundingClientRect();
      const scrolls = element.scrollHeight > element.clientHeight;
      return { top: edges.top, bottom: edges.bottom, scrolls };
    });
    expect(top).toBeGreaterThanOrEqual(0);
    expect(bottom).toBeLessThanOrEqual(view.height + 0.5);
    expect(scrolls).toBe(true);
  };
  // the context menu takes the height of the window: its last entry is reached by scrolling
  const middle = await pagePoint(stage, stage.width / 2, stage.height / 2);
  await page.mouse.click(middle[0], middle[1], { button: 'right' });
  await expectScrollsInWindow(first);
  await menu.getByText('Row 45', { exact: true }).click();
  await expectEngine(page, 'b2bRun == 45');
  // the submenu of its last entry scrolls too, and neither cuts the submenu it opens
  await page.mouse.click(middle[0], middle[1], { button: 'right' });
  await entry('Last').hover();
  await expectScrollsInWindow(submenuOf('Last'));
  await entry('Deeper').hover();
  await submenuOf('Deeper').getByText('Deepest', { exact: true }).click();
  await expectEngine(page, 'b2bRun == -1');
  // the menu of the menu bar scrolls in the room under the bar, and opens its submenu too
  const title = page.locator('.figure-menubar').getByText('Tall', { exact: true });
  await title.click();
  await expectScrollsInWindow(first);
  await menu.getByText('Item 45', { exact: true }).click();
  await expectEngine(page, 'b2bRun == 145');
  await title.click();
  await entry('Sub').hover();
  await submenuOf('Sub').getByText('Twig', { exact: true }).click();
  await expectEngine(page, 'b2bRun == -2');
  await runLine(page, "close('all');");
});
//=============================================================================
test('default menus: the ContextMenu of a legend and of a colorbar', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, TWO_LINES);
  await runLine(page, 'lg = legend(ax, "a", "b"); cb = colorbar(ax); drawnow();');
  const stage = await showFigure(page, '[data-figure-stage]');
  // the middle of an object, from its normalized position in the figure
  const center = async (name: string) => {
    await runLine(page, `${name}.Units = "normalized"; b2bP = ${name}.Position;`);
    const [x, y, w, h] = await engineValue(page, 'b2bP');
    await showTab(page, 'Figure 1');
    return pagePoint(stage, (x + w / 2) * stage.width, (y + h / 2) * stage.height);
  };
  const menu = page.locator('.figure-menu-item');
  // a right click on the legend opens its default menu, the current values marked
  const onLegend = await center('lg');
  await page.mouse.click(onLegend[0], onLegend[1], { button: 'right' });
  await expect(menu.filter({ hasText: /^Edit Title/ })).toBeVisible();
  await menu
    .filter({ hasText: /^Location/ })
    .first()
    .hover();
  await page.locator('.figure-submenu').getByText('Southwest', { exact: true }).click();
  await expectEngine(page, 'strcmp(lg.Location, "southwest")');
  const moved = await center('lg');
  await page.mouse.click(moved[0], moved[1], { button: 'right' });
  await menu
    .filter({ hasText: /^Line Width/ })
    .first()
    .hover();
  await page.locator('.figure-submenu').getByText('2.0', { exact: true }).click();
  await expectEngine(page, 'lg.LineWidth == 2');
  await expectEngine(
    page,
    'strcmp(findall(lg.ContextMenu, "Tag", "scribe:legend:location:southwest").Checked, "on")'
  );
  // the colorbar menu sets its location
  const onColorbar = await center('cb');
  await page.mouse.click(onColorbar[0], onColorbar[1], { button: 'right' });
  await menu
    .filter({ hasText: /^Location/ })
    .first()
    .hover();
  await page.locator('.figure-submenu').getByText('South Outside', { exact: true }).click();
  await expectEngine(page, 'strcmp(cb.Location, "southoutside")');
  await runLine(page, "close('all');");
});
//=============================================================================
test('default menus: the ContextMenu of a data tip', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    [
      "close('all'); f = figure(); ax = axes(f, 'Units', 'normalized');",
      'p = plot(ax, 1:10, 1:10); xlim(ax, [1 10]); ylim(ax, [1 10]);',
      'd1 = datatip(p, 5, 5); d2 = datatip(p, 8, 8); drawnow();',
    ].join(' ')
  );
  const stage = await showFigure(page, '[data-figure-stage]');
  const [x, y, w, h] = await engineValue(page, 'ax.Position');
  await showTab(page, 'Figure 1');
  // the point (5, 5) of the first tip
  const onTip = await pagePoint(
    stage,
    (x + (w * 4) / 9) * stage.width,
    (y + (h * 4) / 9) * stage.height
  );
  const menu = page.locator('.figure-menu-item');
  await page.mouse.click(onTip[0], onTip[1], { button: 'right' });
  await expect(menu.filter({ hasText: /^Export Cursor Data to Workspace/ })).toBeVisible();
  await expect(menu.filter({ hasText: /^Edit Content and Style/ })).toBeVisible();
  // the selection style, marked with the current one
  await menu
    .filter({ hasText: /^Selection Style/ })
    .first()
    .hover();
  await page.locator('.figure-submenu').getByText('Mouse Position', { exact: true }).click();
  await expectEngine(page, 'strcmp(datacursormode(f).SnapToDataVertex, "off")');
  // delete the tip the menu was opened on
  await page.mouse.click(onTip[0], onTip[1], { button: 'right' });
  await menu.filter({ hasText: /^Delete Current Data Tip/ }).click();
  await expectEngine(page, '~isvalid(d1) && isvalid(d2)');
  await runLine(page, "close('all');");
});
//=============================================================================
test('plot edit: move and resize an axes, arrows, legend and undo', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, TWO_LINES);
  await runLine(page, 'lg = legend(ax, "a", "b"); ax.Units = "pixels"; plotedit(f, "on");');
  const stage = await showFigure(page, '.figure-panel__edit');
  await expectEngine(page, 'strcmp(ax.Selected, "on")');
  const [left, bottom, width, height] = await engineValue(page, 'ax.Position');
  await showTab(page, 'Figure 1');
  const box = (await stage.drawing.boundingBox())!;
  const scale = box.width / stage.width;

  // a drag inside the selected axes, away from the lines, moves it
  const inside = await pagePoint(stage, left + width * 0.75, bottom + height * 0.25);
  await drag(page, inside, [inside[0] + 30 * scale, inside[1] - 20 * scale]);
  await expect
    .poll(async () => {
      const position = await engineValue(page, 'ax.Position');
      return [Math.round(position[0] - left), Math.round(position[1] - bottom)];
    })
    .toEqual([30, 20]);
  await showTab(page, 'Figure 1');
  // a drag of the top right handle resizes it
  const corner = await pagePoint(stage, left + 30 + width - 1, bottom + 20 + height - 1);
  await drag(page, corner, [corner[0] - 40 * scale, corner[1] + 30 * scale]);
  await expect
    .poll(async () => {
      const position = await engineValue(page, 'ax.Position');
      return [Math.round(position[2] - width), Math.round(position[3] - height)];
    })
    .toEqual([-40, -30]);
  await showTab(page, 'Figure 1');
  // an arrow key moves the selection by a pixel, Ctrl+Z puts it back
  const [before] = await engineValue(page, 'ax.Position(1)');
  await showTab(page, 'Figure 1');
  await pressOnFigure(page, 'ArrowRight');
  await expect.poll(async () => (await engineValue(page, 'ax.Position(1)'))[0]).toBe(before + 1);
  await showTab(page, 'Figure 1');
  await page.locator('.figure-workspace-history').first().click();
  await expect.poll(async () => (await engineValue(page, 'ax.Position(1)'))[0]).toBe(before);

  // a click selects the legend, a drag places it: its location becomes 'none'
  await showTab(page, 'Figure 1');
  // the legend is in normalized units: it follows the size the page draws
  const [nx, ny, nw, nh] = await engineValue(page, 'lg.Position');
  await showTab(page, 'Figure 1');
  const legendPoint = await pagePoint(
    stage,
    (nx + nw / 2) * stage.width,
    (ny + nh / 2) * stage.height
  );
  await click(page, legendPoint);
  await expectEngine(page, 'strcmp(lg.Selected, "on")');
  await drag(page, legendPoint, [legendPoint[0] - 60 * scale, legendPoint[1] + 50 * scale]);
  await expectEngine(page, 'strcmp(lg.Location, "none")');
  const [mx, my] = await engineValue(page, 'lg.Position');
  expect(Math.round((mx - nx) * stage.width)).toBe(-60);
  expect(Math.round((my - ny) * stage.height)).toBe(-50);
  await runLine(page, "close('all');");
});
//=============================================================================
test('insert gallery: draw a text arrow, type its text, then edit it from its menu', async ({
  page,
}) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, "close('all'); f = figure(); ax = axes(f, 'XLim', [0 10], 'YLim', [0 10]);");
  await showTab(page, 'Figure 1');
  const stage = await showFigure(page, '.figure-panel');
  // the points are read first: reading the engine fronts the console
  const tail = await dataPoint(page, stage, 2, 8);
  const tip = await dataPoint(page, stage, 6, 4);
  const middle = await dataPoint(page, stage, 4, 6);
  await page
    .getByRole('button', { name: /Insert/ })
    .first()
    .click();
  await page.getByText('Text arrow', { exact: true }).first().click();
  // the arrow goes from the press to the release, its text is typed in place
  await drag(page, tail, tip);
  const editor = page.locator('.figure-text-editor');
  await expect(editor).toBeFocused({ timeout: 20_000 });
  await page.keyboard.type('Peak');
  // a click elsewhere ends the typing; Enter starts a new line
  await click(page, await pagePoint(stage, 10, 10));
  await expectEngine(
    page,
    "numel(findall(f, 'Type', 'textarrowshape')) == 1 && " +
      "strcmp(char(findall(f, 'Type', 'textarrowshape').String), 'Peak')"
  );
  // the text is drawn above and left of the tail, away from the head; it takes the arrow
  await runLine(page, "b2bT = findall(f, 'Type', 'textarrowshape'); b2bX0 = b2bT.X;");
  await expectEngine(
    page,
    "strcmp(b2bT.HorizontalAlignment, 'right') && strcmp(b2bT.VerticalAlignment, 'bottom')"
  );
  await drag(page, [tail[0] - 15, tail[1] - 8], [tail[0] + 25, tail[1] - 8]);
  await expectEngine(page, 'b2bT.X(1) > b2bX0(1) && abs(diff(b2bT.X) - diff(b2bX0)) < 1e-9');
  await pressOnFigure(page, 'Control+z');
  await expectEngine(page, 'isequal(b2bT.X, b2bX0)');
  // in the edit mode, its menu changes the head
  await runLine(page, "plotedit(f, 'on'); b2bT = findall(f, 'Type', 'textarrowshape');");
  await showFigure(page, '.figure-panel__edit');
  await page.mouse.click(middle[0], middle[1], { button: 'right' });
  const menu = page.locator('.figure-menu-item');
  await menu
    .filter({ hasText: /^Head Style/ })
    .first()
    .hover();
  await page.locator('.figure-submenu').getByText('Diamond', { exact: true }).click();
  await expectEngine(page, "strcmp(b2bT.HeadStyle, 'diamond')");
  await runLine(page, "close('all');");
});
//=============================================================================
test('brushing: Shift toggles, a box in 3-D, Create Variable', async ({ page, context }) => {
  test.setTimeout(300_000);
  await context.grantPermissions(['clipboard-read', 'clipboard-write']);
  await page.goto('/');
  await runLine(
    page,
    "close('all'); clear brushedData; f = figure(); ax = axes(f, 'XLim', [0 11], 'YLim', [0 11]); hold(ax, 'on'); h = plot(ax, 1:10, 1:10, 'LineStyle', 'none', 'Marker', 'o'); brush(f, 'on');"
  );
  const stage = await showFigure(page, '.figure-panel__brush');
  // a box over the first five points brushes them
  await drag(page, await dataPoint(page, stage, 0.5, 0.5), await dataPoint(page, stage, 5.5, 5.5));
  await expectEngine(page, 'isequal(find(h.BrushData), 1:5)');
  // with Shift, a box over points 4 to 7 changes their state
  await drag(
    page,
    await dataPoint(page, stage, 3.5, 3.5),
    await dataPoint(page, stage, 7.5, 7.5),
    true
  );
  await expectEngine(page, 'isequal(find(h.BrushData), [1 2 3 6 7])');
  // the menu puts the brushed points in the workspace
  const point = await dataPoint(page, stage, 2, 2);
  await page.mouse.click(point[0], point[1], { button: 'right' });
  await page.getByText('Create Variable', { exact: true }).click();
  await expectEngine(page, "isequal(brushedData, [[1 2 3 6 7]', [1 2 3 6 7]'])");
  // and copies them as text, a row per point (Windows reads the lines back with CRLF)
  await page.mouse.click(point[0], point[1], { button: 'right' });
  await page.getByText('Copy to clipboard', { exact: true }).click();
  await expect
    .poll(() =>
      page.evaluate(async () => (await navigator.clipboard.readText()).replace(/\r\n/g, '\n'))
    )
    .toBe('1\t1\n2\t2\n3\t3\n6\t6\n7\t7');

  // a box in a 3-D view brushes the points drawn inside it
  await runLine(
    page,
    "clf(f); ax = axes(f); h = plot3(ax, 1:10, 1:10, 1:10, 'LineStyle', 'none', 'Marker', 'o'); view(ax, 3); brush(f, 'on');"
  );
  const stage3d = await showFigure(page, '.figure-panel__brush');
  await runLine(
    page,
    '[b2bX, b2bY] = nelson.graphics.internal.dataToFigurePixels(ax, [1 4], [1 4], [1 4]);'
  );
  const [x1, x4, y1, y4] = await engineValue(page, '[b2bX b2bY]');
  await showTab(page, 'Figure 1');
  await drag(
    page,
    await pagePoint(stage3d, Math.min(x1, x4) - 6, Math.min(y1, y4) - 6),
    await pagePoint(stage3d, Math.max(x1, x4) + 6, Math.max(y1, y4) + 6)
  );
  await expectEngine(page, 'isequal(find(h.BrushData), 1:4)');
  await runLine(page, "close('all');");
});
//=============================================================================
