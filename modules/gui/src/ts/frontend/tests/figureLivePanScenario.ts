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
import { selectInspectorObject } from './figureObjects';
import {
  figureDrawingSize,
  sameLayoutAsFresh,
  showFigureBars,
  waitForFigureLayout,
} from './figureBars';
import { figureCommands } from './figureCommands';
//=============================================================================
export async function figureLivePanScenario(page: Page) {
  const run = figureCommands(page, 'live-pan');
  const ready = () => expect(page.locator('.figure-workspace-status')).not.toContainText('Pending');
  await page.goto('/');
  await page.getByRole('tab', { name: 'Command Window', exact: true }).click();
  await expect(page.locator('.console-host').first()).toContainText('connected:', {
    timeout: 120000,
  });
  const build = ([s1, s2, s3, s4]: string[]) =>
    `${s1}=subplot(2,2,1); plot(1:5); title('Signal'); ${s2}=subplot(2,2,2); t=linspace(0,4*pi,200); plot3(cos(t),sin(t),t); title('Helix'); ${s3}=subplot(2,2,3); surf(peaks(25)); title('Surface'); ${s4}=subplot(2,2,4); plot(5:-1:1); title('Other')`;
  const axes = ['a1', 'a2', 'a3', 'a4'];
  const cells = `[${axes.map((name) => `get(${name},'SubplotCell_Hidden')`).join(';')}]`;
  await run(
    `close('all'); f=figure('Name','Live pan','WindowStyle','docked'); ${build(
      axes
    )}; drawnow(); cells=${cells}`
  );
  await page.getByRole('tab', { name: /Live pan/ }).click();
  await showFigureBars(page);
  await page.getByRole('button', { name: 'Properties', exact: true }).click();
  const size = await figureDrawingSize(page);
  const show = async () => {
    await page.getByRole('tab', { name: /Live pan/ }).click();
    await waitForFigureLayout(page);
  };
  for (const [label, ax, fx, fy] of [
    ['Signal', 'a1', 0.3, 0.3],
    ['Helix', 'a2', 0.75, 0.3],
    ['Surface', 'a3', 0.3, 0.7],
  ] as const) {
    await selectInspectorObject(page, `axes (${label})`);
    const state = `[${ax}.XLim ${ax}.YLim ${ax}.ZLim ${ax}.CameraPosition ${ax}.CameraTarget ${ax}.CameraViewAngle]`;
    for (const projection of label === 'Signal'
      ? ['orthographic']
      : ['orthographic', 'perspective']) {
      await page
        .getByRole('combobox', { name: 'Projection', exact: true })
        .selectOption(projection);
      await page.getByRole('button', { name: 'Fit', exact: true }).click();
      await ready();
      // The projection lays the grid out again and the automatic limits follow the new box:
      // the fitted state is read from the engine, and the inspector shows it once it is idle.
      await run(`fitted=${state}`);
      await show();
      const initial = await page.getByRole('textbox', { name: 'XLim', exact: true }).inputValue();
      const drawing = page.locator('.figure-panel__canvas');
      const reference = await drawing.screenshot();
      const box = await drawing.boundingBox();
      if (!box) throw new Error('Figure drawing area is missing');
      const x = box.x + box.width * fx,
        y = box.y + box.height * fy;
      await page.getByRole('button', { name: 'Pan', exact: true }).click();
      await page.mouse.move(x, y);
      await page.mouse.down();
      try {
        await page.mouse.move(x + 20, y - 10, { steps: 12 });
        // The inspector receives actual engine properties, with the mouse still down.
        const limits = page.getByRole('textbox', { name: 'XLim', exact: true });
        await expect(limits).not.toHaveValue(initial);
        await ready();
        const partial = await limits.inputValue();
        const partialImage = await drawing.screenshot();
        expect(partialImage.equals(reference)).toBe(false);
        await page.mouse.move(x + 55, y - 25, { steps: 40 });
        await expect(limits).not.toHaveValue(partial);
        await ready();
        await drawing.screenshot({
          path: test.info().outputPath(`${label}-${projection}-held.png`),
        });
      } finally {
        await page.mouse.up();
      }
      // Fit immediately after release must run after the final pan displacement.
      await page.getByRole('button', { name: 'Fit', exact: true }).click();
      await ready();
      await expect(page.getByRole('textbox', { name: 'XLim', exact: true })).toHaveValue(initial);
      await expect.poll(async () => (await drawing.screenshot()).equals(reference)).toBe(true);
      await run(`asserts.isapprox(${state},fitted,1e-8)`);
      await show();
    }
  }
  // The pictures match after each Fit, so no pan moved a subplot. The projections chosen
  // lay the grid out as they do on a fresh figure, and the subplots keep their cells.
  expect(await figureDrawingSize(page)).toEqual(size);
  await run(`${sameLayoutAsFresh(size, axes, build)}; asserts.isequal(${cells},cells); close(f)`);
}
//=============================================================================
