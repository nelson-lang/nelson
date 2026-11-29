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
import { runLine, terminalText } from './helpers';
//=============================================================================
// getframe and saveas ask a page for their pictures: served to a browser, the desktop
// page draws them, with the code that draws the figure on screen.
test('draws getframe and saveas pictures in the page', async ({ page }) => {
  let captures = 0;
  page.on('websocket', (socket) => {
    socket.on('framesent', (event) => {
      const payload = event.payload;
      const text = typeof payload === 'string' ? payload : payload.toString('latin1');
      if (text.includes('export.result')) captures += 1;
    });
  });
  await page.goto('/');
  await page.getByRole('tab', { name: 'Command Window', exact: true }).click();
  await expect(page.locator('.console-host').first()).toContainText('connected:', {
    timeout: 120000,
  });
  await runLine(
    page,
    "close('all'); f = figure('Visible', 'off', 'Position', [100 100 400 300], 'Color', [1 1 1]); surf(peaks(20));"
  );
  // A surface drawn by the page hides its back faces: most of its box is coloured.
  await runLine(
    page,
    "fr = getframe(f); c = fr.cdata; coloured = mean(mean(max(c, [], 3) - min(c, [], 3) > 40)); fprintf('FRAME %d %d %.2f\\n', size(c, 1) > 0, size(c, 3), coloured);"
  );
  await expect.poll(() => terminalText(page)).toMatch(/FRAME 1 3 0\.[1-9]/);
  expect(captures).toBeGreaterThan(0);
  const before = captures;
  await runLine(
    page,
    "p = [tempname(), '.png']; saveas(f, p); im = imread(p); fprintf('SAVED %d\\n', size(im, 2) > 400); rmfile(p); close(f);"
  );
  await expect.poll(() => terminalText(page)).toContain('SAVED 1');
  expect(captures).toBeGreaterThan(before);
});
//=============================================================================
