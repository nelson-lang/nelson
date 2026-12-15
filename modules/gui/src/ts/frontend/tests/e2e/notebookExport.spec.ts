//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { test, expect, type Page, type Locator } from '@playwright/test';
//=============================================================================
async function openNotebook(page: Page): Promise<Locator> {
  await page.getByRole('button', { name: 'New Notebook' }).first().click();
  const notebook = page.locator('.nls-panel').first();
  await expect(notebook).toBeVisible({ timeout: 15_000 });
  return notebook;
}
//=============================================================================
async function exportAs(notebook: Locator, item: string): Promise<void> {
  await notebook.locator('summary', { hasText: 'Export' }).click();
  await notebook.getByRole('button', { name: item, exact: true }).click();
}
//=============================================================================
test.beforeEach(async ({ page }) => {
  await page.goto('/');
  await expect(page.locator('.console-host').first()).toBeVisible();
});
//=============================================================================
test('PDF export prints the rendered document from a hidden frame', async ({ page }) => {
  const notebook = await openNotebook(page);
  await page.evaluate(() => {
    const printed: string[] = [];
    (window as unknown as { __printed: string[] }).__printed = printed;
    new MutationObserver((records) => {
      for (const record of records)
        for (const node of Array.from(record.addedNodes))
          if (node instanceof HTMLIFrameElement)
            setTimeout(() => printed.push(node.contentDocument?.documentElement.outerHTML ?? ''));
    }).observe(document.body, { childList: true });
  });
  await exportAs(notebook, 'PDF / Print…');
  await expect
    .poll(() =>
      page.evaluate(() => (window as unknown as { __printed: string[] }).__printed.length)
    )
    .toBe(1);
  const html = await page.evaluate(
    () => (window as unknown as { __printed: string[] }).__printed[0]
  );
  expect(html).toContain('<title>notebook</title>');
  expect(html).toContain('@media print');
});
//=============================================================================
test('Markdown export is named after the document', async ({ page }) => {
  const notebook = await openNotebook(page);
  const download = page.waitForEvent('download');
  await exportAs(notebook, 'Markdown…');
  expect((await download).suggestedFilename()).toBe('notebook.md');
});
//=============================================================================
