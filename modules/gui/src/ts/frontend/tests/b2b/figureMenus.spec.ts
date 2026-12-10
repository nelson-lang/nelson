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
// menus of the user, and the Ctrl+key accelerators.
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
