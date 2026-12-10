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
// Copy figure of the figure window puts the picture the engine draws in the clipboard.
//=============================================================================
test('figure window: Copy figure puts a PNG of the figure in the clipboard', async ({
  page,
  context,
}) => {
  test.setTimeout(300_000);
  await context.grantPermissions(['clipboard-read', 'clipboard-write']);
  await page.goto('/');
  await runLine(page, "close('all'); f = figure('Position', [100 100 400 300]); plot(1:10);");
  await showTab(page, 'Figure 1');
  await expect(page.locator('.figure-panel__canvas').first()).toBeVisible({ timeout: 30_000 });
  await page.getByRole('button', { name: 'More figure actions' }).first().click();
  await page.getByRole('button', { name: 'Copy figure' }).click();
  // the first bytes and the size of the PNG read back from the clipboard
  const read = async () =>
    page.evaluate(async () => {
      try {
        const [item] = await navigator.clipboard.read();
        if (!item || !item.types.includes('image/png')) return null;
        const bytes = new Uint8Array(await (await item.getType('image/png')).arrayBuffer());
        return { head: Array.from(bytes.slice(1, 4)), size: bytes.length };
      } catch {
        return null;
      }
    });
  await expect.poll(read, { timeout: 30_000 }).not.toBeNull();
  const png = (await read())!;
  expect(String.fromCharCode(...png.head)).toBe('PNG');
  expect(png.size).toBeGreaterThan(1000);
  await runLine(page, "close('all');");
});
//=============================================================================
