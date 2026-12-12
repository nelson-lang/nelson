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
// to the pixel the engine allows a 3D fit to settle in. A camera placed by hand keeps the
// room its decorations took: with `cameraByCommand`, a fresh axes whose live camera is manual
// is given that camera alone, as the command did, and not first the view it shows.
export function sameLayoutAsFresh(
  size: [number, number],
  live: string[],
  build: (names: string[]) => string,
  cameraByCommand = false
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
    `freshFigure=figure('Visible','off'); nelson.graphics.internal.webFigureSize(freshFigure,${width},${height}); ` +
    `${build(fresh)}; drawnow(); L=[${live.join(' ')}]; G=[${fresh.join(' ')}]; ` +
    `for k=1:numel(L), G(k).Projection=L(k).Projection; ` +
    `if ~isequal(L(k).View,[0 90])${
      cameraByCommand ? " && strcmp(L(k).CameraPositionMode,'auto')" : ''
    }, view(G(k),L(k).View); end; ${manual} end; drawnow(); ` +
    `expected=${positions(fresh)}; close(freshFigure); ` +
    `asserts.isapprox(${positions(live)}.*[${width} ${height} ${width} ${height}],` +
    `expected.*[${width} ${height} ${width} ${height}],0,1)`
  );
}
//=============================================================================
//=============================================================================
// The modes are on the toolbar of each axes; their keys (p, r, z, b, Escape for
// the inspection) work on the focused figure.
export async function chooseFigureMode(
  figure: Page | Locator,
  key: 'p' | 'r' | 'z' | 'b' | 'Escape'
) {
  // the figure may be the page, a region holding the panel or the panel itself
  const inner = figure.locator('.figure-panel').first();
  const panel = 'press' in figure && !(await inner.count()) ? (figure as Locator) : inner;
  await panel.press(key);
  // the engine answers the key first, a figure callback may own it: the mode comes after
  const overlays = { p: 'pan', r: 'rotate', z: 'zoom', b: 'brush' } as const;
  if (key === 'Escape')
    await expect(
      panel.locator(
        Object.values(overlays)
          .map((mode) => `.figure-panel__${mode}`)
          .join(', ')
      )
    ).toHaveCount(0);
  else await expect(panel.locator(`.figure-panel__${overlays[key]}`).first()).toBeAttached();
}
//=============================================================================
// The toolbar of the axes under the pointer, at a fraction of the drawing area.
export async function hoverAxesToolbar(figure: Page | Locator, fx = 0.5, fy = 0.5) {
  const box = await figure.locator('.figure-panel__canvas').first().boundingBox();
  if (!box) throw new Error('Figure drawing area is missing');
  const page = 'keyboard' in figure ? figure : figure.page();
  await page.mouse.move(box.x + box.width * fx, box.y + box.height * fy);
  const toolbar = figure.getByRole('toolbar', { name: 'Axes toolbar', exact: true }).first();
  await expect(toolbar).toBeVisible();
  return toolbar;
}
//=============================================================================
