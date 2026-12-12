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
// menu opens a dialog box and waits: a press on one of its buttons gives the answer.
//=============================================================================
async function expectEngine(page: Page, expression: string) {
  await expect
    .poll(async () => (await engineValue(page, `double(${expression})`))[0], { timeout: 20_000 })
    .toBe(1);
}
//=============================================================================
test('menu answers the button pressed', async ({ page }) => {
  test.setTimeout(300_000);
  await page.goto('/');
  await runLine(page, "close('all'); clear('choice');");
  await runLine(page, "choice = menu('Choose a color', 'Red', 'Green', 'Blue');", false);
  await expect(page.locator('.statusbar')).not.toHaveText(/Ready$/, { timeout: 20_000 });
  await showTab(page, 'MENU');
  const dialog = page.locator('.figure-panel');
  await expect(dialog).toContainText('Choose a color', { timeout: 20_000 });
  const green = dialog.getByRole('button', { name: 'Green', exact: true });
  await expect(green).toBeVisible();
  await green.click();
  await expect(page.locator('.statusbar')).toHaveText(/Ready$/, { timeout: 20_000 });
  await expectEngine(page, "exist('choice', 'var') && isequal(choice, 2)");
  // the dialog box is gone
  await expectEngine(page, "isempty(findall(groot, 'Type', 'figure', 'Name', 'MENU'))");
});
//=============================================================================
