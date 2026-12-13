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
// The menu bar of a figure window: the default menus of MenuBar 'figure' before the
// menus of the user, and the Ctrl+key accelerators of both.
//=============================================================================
async function expectEngine(page: Page, expression: string) {
  await expect
    .poll(async () => (await engineValue(page, `double(${expression})`))[0], { timeout: 20_000 })
    .toBe(1);
  await showTab(page, 'Figure 1');
}
//=============================================================================
test('menu bar: default menus, a menu of the user and its accelerator', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    [
      "close('all'); f = figure(); plot(1:10);",
      "m = uimenu(f, 'Label', '&Run');",
      "g = uimenu(m, 'Label', 'Go', 'Accelerator', 'k', 'Callback', @(src, event) set(src, 'UserData', 1));",
    ].join(' ')
  );
  await showTab(page, 'Figure 1');
  const bar = page.locator('.figure-menubar');
  await expect(bar).toBeVisible({ timeout: 30_000 });
  // the mnemonic mark is not shown; the default menus come first
  await expect(bar.locator(':scope > div > div:first-child')).toHaveText([
    'File',
    'Edit',
    'View',
    'Insert',
    'Tools',
    'Help',
    'Run',
  ]);
  await bar.getByText('Run', { exact: true }).click();
  await expect(bar.locator('.figure-menu-accelerator')).toHaveText('Ctrl+K');
  await bar.getByText('Run', { exact: true }).click();
  // Ctrl+K runs it
  await page.locator('.figure-panel').first().focus();
  await page.keyboard.press('Control+k');
  await expectEngine(page, 'isequal(g.UserData, 1)');
  // Tools > Pan turns the pan mode on
  await bar.getByText('Tools', { exact: true }).click();
  await bar.locator('.figure-menu-item', { hasText: /^Pan/ }).click();
  await expectEngine(page, 'strcmp(pan(f).Enable, "on")');
  // MenuBar 'none' keeps the menus of the user alone
  await runLine(page, "f.MenuBar = 'none';");
  await showTab(page, 'Figure 1');
  await expect(bar.locator(':scope > div > div:first-child')).toHaveText(['Run'], {
    timeout: 20_000,
  });
  await runLine(page, "close('all');");
});
//=============================================================================
test('menu bar: the default menus are uimenu objects of the figure', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    [
      "close('all'); f = figure(); plot(1:10); uimenu(f, 'Label', 'Run');",
      "v = findall(f, 'Tag', 'figMenuView'); v.Text = 'Display';",
      "set(findall(f, 'Tag', 'figMenuInsert'), 'Visible', 'off');",
    ].join(' ')
  );
  await showTab(page, 'Figure 1');
  const bar = page.locator('.figure-menubar');
  await expect(bar).toBeVisible({ timeout: 30_000 });
  // the Text the user gave shows, a menu made invisible goes away
  await expect(bar.locator(':scope > div > div:first-child')).toHaveText([
    'File',
    'Edit',
    'Display',
    'Tools',
    'Help',
    'Run',
  ]);
  // an item the engine runs: View > Figure toolbar hides the toolbar
  await bar.getByText('Display', { exact: true }).click();
  await bar.locator('.figure-menu-item', { hasText: /^Figure toolbar/ }).click();
  await expectEngine(page, 'strcmp(f.ToolBar, "none")');
  // a MenuSelectedFcn given to a default item runs instead of the window's action
  await runLine(
    page,
    "set(findall(f, 'Tag', 'figMenuPan'), 'MenuSelectedFcn', @(s, e) set(f, 'UserData', 7));"
  );
  await showTab(page, 'Figure 1');
  await bar.getByText('Tools', { exact: true }).click();
  await bar.locator('.figure-menu-item', { hasText: /^Pan/ }).click();
  await expectEngine(page, 'isequal(f.UserData, 7) && strcmp(pan(f).Enable, "off")');
  await runLine(page, "close('all');");
});
//=============================================================================
test('menu bar: a figure without menus of the user shows the default menus', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, "close('all'); f = figure(); plot(1:10);");
  await showTab(page, 'Figure 1');
  const bar = page.locator('.figure-menubar');
  await expect(bar).toBeVisible({ timeout: 30_000 });
  await expect(bar.locator(':scope > div > div:first-child')).toHaveText([
    'File',
    'Edit',
    'View',
    'Insert',
    'Tools',
    'Help',
  ]);
  // the bar is the first row of the figure, above its toolbar
  const barBox = (await bar.boundingBox())!;
  const toolbarBox = (await page
    .locator('.figure-panel .figure-workspace-header')
    .first()
    .boundingBox())!;
  expect(barBox.y + barBox.height).toBeLessThanOrEqual(toolbarBox.y + 1);
  // MenuBar 'none' leaves no bar, 'figure' brings it back
  await runLine(page, "f.MenuBar = 'none';");
  await showTab(page, 'Figure 1');
  await expect(bar).toHaveCount(0, { timeout: 20_000 });
  await runLine(page, "f.MenuBar = 'figure';");
  await showTab(page, 'Figure 1');
  await expect(bar).toBeVisible({ timeout: 20_000 });
  await runLine(page, "close('all');");
});
//=============================================================================
test('menu bar: the default items show their accelerators and run on Ctrl+key', async ({
  page,
}) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(
    page,
    [
      "close('all'); f = figure(); plot(1:10);",
      "e = uicontrol(f, 'Style', 'edit', 'String', 'abc', 'Position', [20 20 80 24]);",
      "an = annotation(f, 'arrow', [0.2 0.4], [0.5 0.6]);",
      // Save runs in the engine: a MenuSelectedFcn stands for its dialog
      "set(findall(f, 'Tag', 'figMenuFileSave'), 'MenuSelectedFcn', @(s, e) set(f, 'UserData', 5));",
      "f.KeyPressFcn = @(s, k) setappdata(f, 'b2bKey', k.Key);",
    ].join(' ')
  );
  await showTab(page, 'Figure 1');
  const bar = page.locator('.figure-menubar');
  await expect(bar).toBeVisible({ timeout: 30_000 });
  const entry = (text: RegExp) => bar.locator('.figure-menu-item', { hasText: text });
  const shortcut = (text: RegExp) => entry(text).locator('.figure-menu-accelerator');
  // the accelerators show at the right of the items
  await bar.getByText('File', { exact: true }).click();
  await expect(shortcut(/^Open/)).toHaveText('Ctrl+O');
  await expect(shortcut(/^Close/)).toHaveText('Ctrl+W');
  await expect(shortcut(/^Save(?! as)/)).toHaveText('Ctrl+S');
  await expect(shortcut(/^Print/)).toHaveText('Ctrl+P');
  await bar.getByText('Edit', { exact: true }).click();
  await expect(shortcut(/^Undo/)).toHaveText('Ctrl+Z');
  await expect(shortcut(/^Redo/)).toHaveText('Ctrl+Y');
  await expect(shortcut(/^Select All/)).toHaveText('Ctrl+A');
  // cut, copy, paste, delete and select all wait for the plot edit mode
  await expect(entry(/^Cut/)).toHaveAttribute('aria-disabled', 'true');
  await expect(entry(/^Select All/)).toHaveAttribute('aria-disabled', 'true');
  await bar.getByText('Edit', { exact: true }).click();
  // Ctrl+S runs the item of the engine, and the KeyPressFcn of the figure has the key
  const panel = page.locator('.figure-panel').first();
  await panel.focus();
  await page.keyboard.press('Control+s');
  await expectEngine(page, 'isequal(f.UserData, 5)');
  await expectEngine(page, 'isequal(getappdata(f, "b2bKey"), \'s\')');
  // Insert > Legend, then Ctrl+Z undoes it
  await bar.getByText('Insert', { exact: true }).click();
  await entry(/^Legend/).click();
  await expectEngine(page, '~isempty(f.CurrentAxes.Legend)');
  await panel.focus();
  await page.keyboard.press('Control+z');
  await expectEngine(page, 'isempty(f.CurrentAxes.Legend)');
  // in the plot edit mode, Ctrl+A selects the axes and the annotation, and Cut is offered
  await bar.getByText('Tools', { exact: true }).click();
  await entry(/^Edit Plot/).click();
  await expectEngine(page, 'plotedit(f, "isactive") && strcmp(an.Selected, "off")');
  await panel.focus();
  await page.keyboard.press('Control+a');
  await expectEngine(page, 'strcmp(f.CurrentAxes.Selected, "on") && strcmp(an.Selected, "on")');
  await bar.getByText('Edit', { exact: true }).click();
  await expect(entry(/^Cut/)).not.toHaveAttribute('aria-disabled', 'true');
  await bar.getByText('Edit', { exact: true }).click();
  // a key typed in a field of the figure stays there
  await page.locator('.figure-panel input').first().click();
  await page.keyboard.press('Control+w');
  await runLine(page, 'f.UserData = 9;');
  await expectEngine(page, 'isgraphics(f) && isequal(f.UserData, 9)');
  // Ctrl+W closes the figure
  await showTab(page, 'Figure 1');
  await panel.focus();
  await page.keyboard.press('Control+w');
  await expect
    .poll(
      async () => (await engineValue(page, "double(isempty(findall(groot, 'Type', 'figure')))"))[0],
      {
        timeout: 20_000,
      }
    )
    .toBe(1);
});
//=============================================================================
test('menu bar: Insert offers a label only on an axes', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, "close('all'); f = figure();");
  await showTab(page, 'Figure 1');
  const bar = page.locator('.figure-menubar');
  await expect(bar).toBeVisible({ timeout: 30_000 });
  const entry = (text: RegExp) => bar.locator('.figure-menu-item', { hasText: text });
  await bar.getByText('Insert', { exact: true }).click();
  for (const text of [/^X label/, /^Y label/, /^Z label/, /^Title/, /^Legend/, /^Colorbar/]) {
    await expect(entry(text)).toHaveAttribute('aria-disabled', 'true');
  }
  await expect(entry(/^Line/)).not.toHaveAttribute('aria-disabled', 'true');
  await bar.getByText('Insert', { exact: true }).click();
  // a 2-D axes takes all but the z label and the light, a 3-D axes takes them too
  await runLine(page, 'plot(1:10);');
  await showTab(page, 'Figure 1');
  await bar.getByText('Insert', { exact: true }).click();
  await expect(entry(/^X label/)).not.toHaveAttribute('aria-disabled', 'true', { timeout: 20_000 });
  await expect(entry(/^Z label/)).toHaveAttribute('aria-disabled', 'true');
  await expect(entry(/^Light source/)).toHaveAttribute('aria-disabled', 'true');
  await bar.getByText('Insert', { exact: true }).click();
  await runLine(page, 'surf(peaks(10));');
  await showTab(page, 'Figure 1');
  await bar.getByText('Insert', { exact: true }).click();
  await expect(entry(/^Z label/)).not.toHaveAttribute('aria-disabled', 'true', { timeout: 20_000 });
  await entry(/^Z label/).click();
  await expectEngine(page, '~isempty(f.CurrentAxes.ZLabel.String)');
  await bar.getByText('Insert', { exact: true }).click();
  await entry(/^Light source/).click();
  await expectEngine(page, "numel(findall(f, 'Type', 'light')) == 1");
  await runLine(page, "close('all');");
});
