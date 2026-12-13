//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { test, expect, type Page } from '@playwright/test';
import { runLine, showTab } from './helpers';
//=============================================================================
// A Notebook keeps its cells' figures alive inline. Once the engine destroys
// them (close all at the console), their numbers are free: a figure made at the
// console takes one and must open as a desktop tab, even when the page that
// owned the notebook closed without releasing its figures.
//=============================================================================
async function openSampleNotebook(page: Page) {
  await page.getByRole('button', { name: 'New Notebook' }).first().click();
  const notebook = page.locator('.nls-panel').first();
  // the sample runs: its curve and its surface stay alive inline
  await expect(notebook.locator('.nls-figure-live')).toHaveCount(2, { timeout: 60_000 });
  return notebook;
}
//=============================================================================
test('a console figure opens its tab after the notebook figures are closed', async ({
  page,
  browser,
}) => {
  // a page closed with a notebook open leaves its figures to the engine
  const other = await browser.newContext();
  const left = await other.newPage();
  await left.goto('/');
  await expect(left.locator('.statusbar')).toHaveText(/Ready$/, { timeout: 60_000 });
  await openSampleNotebook(left);
  await other.close();

  await page.goto('/');
  await expect(page.locator('.statusbar')).toHaveText(/Ready$/, { timeout: 60_000 });
  await runLine(page, "close('all'); nbf_a = figure('Name', 'After notebook'); drawnow();");
  await expect(page.getByRole('tab', { name: /After notebook/ })).toBeVisible({ timeout: 30_000 });

  // with the notebook open in this page, its cells fall back to their pictures
  // (no current figure first: the sample's plot would draw into it)
  await runLine(page, "close('all')");
  const notebook = await openSampleNotebook(page);
  await runLine(page, "close('all'); nbf_b = figure('Name', 'Beside notebook'); drawnow();");
  await expect(page.getByRole('tab', { name: /Beside notebook/ })).toBeVisible({
    timeout: 30_000,
  });
  await showTab(page, 'Notebook');
  await expect(notebook.locator('.nls-figure-live')).toHaveCount(0);
  await expect(notebook.locator('img.nls-figure')).toHaveCount(2);
  await runLine(page, "close('all'); clear nbf_a nbf_b");
});
//=============================================================================
