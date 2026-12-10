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
import { figureMenuAction, selectInspectorObject } from './figureObjects';
import {
  chooseFigureMode,
  figureDrawingSize,
  sameLayoutAsFresh,
  showFigureBars,
  waitForFigureLayout,
} from './figureBars';
import { figureCommands } from './figureCommands';
//=============================================================================
export async function figureFitScenario(page: Page) {
  const run = figureCommands(page, 'fit-check');
  const show = async () => {
    await page.getByRole('tab', { name: /Fit subplots/ }).click();
    await waitForFigureLayout(page);
  };
  const fit = async () => {
    await page.getByRole('button', { name: 'Fit', exact: true }).click();
    await expect(page.locator('.figure-workspace-status')).not.toContainText('Pending');
  };
  const drag = async (tool: 'Pan' | 'Rotate', fx: number, dx: number, dy: number) => {
    // the modes are on the toolbar of each axes and on their keys
    await chooseFigureMode(page, tool === 'Pan' ? 'p' : 'r');
    const overlay = page.locator(tool === 'Pan' ? '.figure-panel__pan' : '.figure-panel__rotate');
    const box = await overlay.boundingBox();
    if (!box) throw new Error('Figure interaction surface is missing');
    const x = box.x + box.width * fx,
      y = box.y + box.height * (fx > 0.5 ? 0.3 : 0.7);
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x + dx, y + dy, { steps: 12 });
    await page.mouse.up();
    // leave the drawing area, so no hover frame sits on a neighbour when it is compared
    await page.mouse.move(0, 0);
  };
  const build = ([s1, s2, s3, s4]: string[]) =>
    `${s1}=subplot(2,2,1); plot(1:5); title('Signal'); ${s2}=subplot(2,2,2); t=linspace(0,4*pi,200); plot3(cos(t),sin(t),t); title('Helix'); ${s3}=subplot(2,2,3); surf(peaks(25)); title('Surface'); ${s4}=subplot(2,2,4); plot(5:-1:1); title('Other')`;
  const axes = ['a1', 'a2', 'a3', 'a4'];
  const positions = '[a1.Position;a2.Position;a3.Position;a4.Position]';
  const cells = `[${axes.map((name) => `get(${name},'SubplotCell_Hidden')`).join(';')}]`;
  await page.goto('/');
  await page.getByRole('tab', { name: 'Command Window', exact: true }).click();
  await expect(page.locator('.console-host').first()).toContainText('connected:', {
    timeout: 120000,
  });
  await run(
    `close('all'); f=figure('Name','Fit subplots','WindowStyle','docked'); ${build(
      axes
    )}; drawnow()`
  );
  await show();
  await showFigureBars(page);
  await page.getByRole('button', { name: 'Properties', exact: true }).click();
  const size = await figureDrawingSize(page);
  await run(`cells=${cells}`);
  await show();
  for (const [label, ax, fx] of [
    ['Surface', 'a3', 0.3],
    ['Helix', 'a2', 0.75],
  ] as const) {
    await selectInspectorObject(page, `axes (${label})`);
    for (const projection of ['orthographic', 'perspective']) {
      await page
        .getByRole('combobox', { name: 'Projection', exact: true })
        .selectOption(projection);
      await page.getByRole('combobox', { name: 'View preset', exact: true }).selectOption('3d');
      await fit();
      // A new view or projection lays the whole grid out again, as the reference does: the
      // grid is the one a fresh figure gives for these views, and its cells do not move.
      expect(await figureDrawingSize(page)).toEqual(size);
      await run(
        `target=${ax}; baseline=[target.Position target.CameraPosition target.CameraTarget target.CameraUpVector target.CameraViewAngle target.XLim target.YLim target.ZLim]; slots=${positions}; otherLimits=[a1.XLim a1.YLim;a4.XLim a4.YLim]; ${sameLayoutAsFresh(
          size,
          axes,
          build
        )}; asserts.isequal(${cells},cells)`
      );
      await show();
      await page
        .locator('.figure-panel__canvas')
        .screenshot({ path: test.info().outputPath(`${label}-${projection}-reference.png`) });
      for (const [dx, dy] of [
        [40, -25],
        [-180, 130],
      ]) {
        await drag('Pan', fx, dx, dy);
        await expect(page.locator('.figure-workspace-status')).not.toContainText('Pending');
        await figureMenuAction(page, 'Zoom in');
        await fit();
        // The engine state is what the test checks: Fit restores the moved subplot to its
        // baseline and the view is the same, so no subplot moves and no limit changes.
        // The pixels are saved as an artifact but not compared: a byte-exact screenshot is
        // unreliable on a headless renderer (antialiasing, and the 3D tick count sits on a
        // threshold the platform font metrics decide).
        await run(
          `asserts.isapprox([target.Position target.CameraPosition target.CameraTarget target.CameraUpVector target.CameraViewAngle target.XLim target.YLim target.ZLim],baseline,1e-8); asserts.isapprox(${positions},slots,1e-12); asserts.isequal(${cells},cells); asserts.isequal([a1.XLim a1.YLim;a4.XLim a4.YLim],otherLimits); asserts.isequal(target.CameraTargetMode,'auto')`
        );
        await show();
        await page
          .locator('.figure-panel__canvas')
          .screenshot({ path: test.info().outputPath(`${label}-${projection}-after-fit.png`) });
      }
      // Fit clicked immediately after rotation keeps the final orientation, and a second Fit
      // changes nothing: both are checked on the camera and the subplot layout. The new view
      // gives the grid the layout a fresh figure has for it. The drag turns half a degree of
      // azimuth and a degree of elevation per pixel.
      await drag('Rotate', fx, 40, -20);
      await fit();
      await run(
        `asserts.isapprox(target.View,[-57.5 10],1e-8); asserts.isequal(target.CameraPositionMode,'auto'); asserts.isequal(target.CameraTargetMode,'auto'); ${sameLayoutAsFresh(
          size,
          axes,
          build
        )}; asserts.isequal(${cells},cells); asserts.isequal([a1.XLim a1.YLim;a4.XLim a4.YLim],otherLimits); slots=${positions}`
      );
      await show();
      await fit();
      await run(
        `asserts.isapprox(target.View,[-57.5 10],1e-8); asserts.isapprox(${positions},slots,1e-12)`
      );
      await show();
    }
  }
  await run('close(f)');
}
//=============================================================================
