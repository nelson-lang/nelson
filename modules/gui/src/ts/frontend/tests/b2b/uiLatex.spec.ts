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
import { figureCommands } from '../figureCommands';
import { waitForFigureLayout } from '../figureBars';
//=============================================================================
test('sets the math of labels and buttons with a tex or latex interpreter', async ({ page }) => {
  const run = figureCommands(page, 'ui-latex');
  await page.goto('/');
  await page.getByRole('tab', { name: 'Command Window', exact: true }).click();
  await expect(page.locator('.console-host').first()).toContainText('connected:', {
    timeout: 120000,
  });
  await run(
    [
      "close('all'); u=uifigure('Name','UI latex','Position',[100 100 420 260],'Color','w')",
      "uilabel(u,'Position',[20 180 380 60],'Text','$\\frac{a}{b}+\\sqrt{x}$','Interpreter','latex','FontSize',20)",
      "uilabel(u,'Position',[20 120 380 40],'Text','x^2 + \\alpha_0','Interpreter','tex','FontSize',20)",
      "uibutton(u,'Position',[20 40 200 60],'Text','$\\int_0^1 x\\,dx$','Interpreter','latex','FontSize',16)",
      "uilabel(u,'Position',[240 40 170 60],'Text','$\\mathbb{R}$ \\unknown','Interpreter','latex','FontSize',16)",
      "uilabel(u,'Position',[240 120 170 40],'Text','$x$ plain','FontSize',16)",
      'drawnow()',
    ].join('; ')
  );
  await page.getByRole('tab', { name: /UI latex/ }).click();
  await waitForFigureLayout(page);
  const labels = page.locator('.figure-uicontrol--label');
  // the math is set: a fraction and a radical in the first label, a script in the second
  await expect(labels.filter({ has: page.locator('.katex .mfrac') })).toHaveCount(1);
  await expect(labels.filter({ has: page.locator('.katex .sqrt') })).toHaveCount(1);
  await expect(labels.filter({ has: page.locator('.katex .msupsub') })).toHaveCount(1);
  await expect(page.locator('button.figure-uicontrol .katex .mop').first()).toBeVisible();
  // a command that does not read shows its source in red
  const unread = labels.filter({ hasText: '\\unknown' }).locator('span[style*="color"]');
  await expect(unread).toHaveCount(1);
  await expect(unread).toHaveCSS('color', 'rgb(255, 0, 0)');
  // the interpreter 'none' keeps the text as it is
  await expect(labels.filter({ hasText: '$x$ plain' })).toHaveCount(1);
  await page
    .locator('.figure-panel__canvas')
    .first()
    .screenshot({ path: test.info().outputPath('ui-latex.png') });
  await run("close('all')");
});
//=============================================================================
