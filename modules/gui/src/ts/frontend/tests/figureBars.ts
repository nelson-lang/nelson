//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, type Locator, type Page } from '@playwright/test';
//=============================================================================
// The navigation toolbar is always shown; only the plot details bar is a toggle
// of the "More figure actions" menu.
export async function showFigureBars(figure: Page | Locator) {
  await figure.getByRole('button', { name: 'More figure actions', exact: true }).click();
  const toggle = figure.getByRole('button', { name: 'Plot details bar', exact: true });
  if ((await toggle.getAttribute('aria-pressed')) === 'false') {
    await toggle.click();
  } else {
    // The bar is already shown; dismiss the open menu with Escape instead of
    // re-clicking the menu button, which its own open dropdown covers.
    const page = 'keyboard' in figure ? figure : figure.page();
    await page.keyboard.press('Escape');
  }
  await waitForFigureLayout(figure);
}
//=============================================================================
export async function waitForFigureLayout(figure: Page | Locator) {
  // Showing a bar resizes the drawing area; wait for both engine dimensions.
  await expect
    .poll(
      () =>
        figure
          .locator('.figure-panel__canvas > div')
          .first()
          .evaluate((element) => {
            const style = (element as HTMLElement).style;
            return Math.max(
              Math.abs(parseFloat(style.width) - element.parentElement!.clientWidth),
              Math.abs(parseFloat(style.height) - element.parentElement!.clientHeight)
            );
          }),
      { timeout: 15000 }
    )
    .toBeLessThan(1);
}
//=============================================================================
// The size the engine draws the shown figure at, once its drawing area has settled.
export async function figureDrawingSize(figure: Page | Locator): Promise<[number, number]> {
  await waitForFigureLayout(figure);
  return figure
    .locator('.figure-panel__canvas > div')
    .first()
    .evaluate((element) => {
      const style = (element as HTMLElement).style;
      return [Math.round(parseFloat(style.width)), Math.round(parseFloat(style.height))];
    });
}
//=============================================================================
// Nelson code that builds the same subplots on a hidden figure of `size`, gives them the
// final state of the `live` axes by command, and checks that the live ones lay out the same,
// to the pixel the engine allows a 3D fit to settle in.
export function sameLayoutAsFresh(
  size: [number, number],
  live: string[],
  build: (names: string[]) => string
): string {
  const fresh = live.map((_, k) => `freshAxes${k + 1}`);
  const [width, height] = size;
  const positions = (names: string[]) => `[${names.map((name) => `${name}.Position`).join(';')}]`;
  const manual = [
    'CameraPosition',
    'CameraTarget',
    'CameraUpVector',
    'CameraViewAngle',
    'XLim',
    'YLim',
    'ZLim',
  ]
    .map(
      (name) =>
        `if strcmp(L(k).${name}Mode,'manual'), G(k).${name}=L(k).${name}; else, G(k).${name}Mode='auto'; end;`
    )
    .join(' ');
  return (
    `freshFigure=figure('Visible','off'); __web_figure_size__(freshFigure,${width},${height}); ` +
    `${build(fresh)}; drawnow(); L=[${live.join(' ')}]; G=[${fresh.join(' ')}]; ` +
    `for k=1:numel(L), G(k).Projection=L(k).Projection; ` +
    `if ~isequal(L(k).View,[0 90]), view(G(k),L(k).View); end; ${manual} end; drawnow(); ` +
    `expected=${positions(fresh)}; close(freshFigure); ` +
    `asserts.isapprox(${positions(live)}.*[${width} ${height} ${width} ${height}],` +
    `expected.*[${width} ${height} ${width} ${height}],0,1)`
  );
}
//=============================================================================
