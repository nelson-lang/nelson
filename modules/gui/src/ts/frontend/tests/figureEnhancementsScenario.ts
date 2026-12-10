//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, type Page } from '@playwright/test';
import { figureCommands } from './figureCommands';
import { showFigureBars, waitForFigureLayout, chooseFigureMode } from './figureBars';
//=============================================================================
export async function figureEnhancementsScenario(page: Page) {
  page.setDefaultTimeout(20000);
  const run = figureCommands(page, 'enhancement-check');
  const figure = page.locator('.figure-panel').first();
  const show = async () => {
    await page
      .getByRole('tab', { name: /Workspace enhancements/ })
      .first()
      .click();
    await expect(figure).toBeVisible();
    await waitForFigureLayout(figure);
  };
  await page.goto('/');
  await page.getByRole('tab', { name: 'Command Window', exact: true }).click();
  await expect(page.locator('.console-host').first()).toContainText('connected:', {
    timeout: 120000,
  });
  await run(
    "close('all'); f=figure('Name','Workspace enhancements','WindowStyle','docked'); ax=axes('Parent',f,'Position',[.1 .1 .8 .8]); h=line('Parent',ax,'XData',[0 5 10],'YData',[0 5 10],'DisplayName','Signal'); h2=line('Parent',ax,'XData',[0 5 10],'YData',[8 8 8],'DisplayName','Other'); h3=line('Parent',ax,'XData',[0 5 10],'YData',[2 2 2],'DisplayName','Hidden','Visible','off'); set(ax,'XLim',[0 10],'YLim',[0 10])"
  );
  await show();
  const maximize = figure.getByRole('button', { name: 'Full window', exact: true });
  if (await maximize.count()) await maximize.click();
  await showFigureBars(figure);
  await figure.getByRole('button', { name: 'Properties', exact: true }).click();
  await waitForFigureLayout(figure);
  const inspector = figure.getByRole('complementary', { name: 'Figure properties' });
  // the object browser picks the line, the property grid then edits it by property name
  await inspector
    .getByRole('tree', { name: 'Object browser' })
    .getByRole('button', { name: 'line (Signal)', exact: true })
    .click();
  const lineStyle = inspector.getByLabel('LineStyle', { exact: true });
  await lineStyle.selectOption('--');
  await expect(lineStyle).toHaveValue('--');
  await figure.getByRole('button', { name: 'Undo figure edit' }).click();
  await expect(lineStyle).toHaveValue('-');
  await figure.focus();
  await figure.press('Control+Shift+z');
  await expect(lineStyle).toHaveValue('--');
  await inspector.getByLabel('Marker', { exact: true }).selectOption('o');
  await inspector.getByLabel('MarkerSize', { exact: true }).fill('9');
  await inspector.getByLabel('MarkerSize', { exact: true }).press('Enter');
  await expect(inspector.getByLabel('MarkerSize', { exact: true })).toHaveValue('9');
  await inspector.getByLabel('Color picker', { exact: true }).fill('#00ff00');
  await expect(inspector.getByLabel('Color', { exact: true })).toHaveValue('0, 1, 0');
  const legend = figure.getByLabel('Plotted objects', { exact: true });
  await legend.getByRole('button', { name: 'Signal', exact: true }).dblclick();
  await expect(legend.getByRole('button', { name: 'Other', exact: true })).toHaveAttribute(
    'aria-pressed',
    'false'
  );
  await legend.getByRole('button', { name: 'Signal', exact: true }).dblclick();
  await expect(legend.getByRole('button', { name: 'Other', exact: true })).toHaveAttribute(
    'aria-pressed',
    'true'
  );
  await expect(legend.getByRole('button', { name: 'Hidden', exact: true })).toHaveAttribute(
    'aria-pressed',
    'false'
  );
  await run(
    "asserts.isequal(h.LineStyle,'--'); asserts.isequal(h.Marker,'o'); asserts.isequal(h.MarkerSize,9); asserts.isequal(h.Color,[0 1 0]); asserts.isequal(char(h2.Visible),'on'); asserts.isequal(char(h3.Visible),'off')"
  );
  await show();
  await chooseFigureMode(figure, 'Escape');
  const canvas = figure.locator('.figure-panel__canvas');
  const box = await canvas.boundingBox();
  if (!box) throw new Error('Missing drawing area');
  // a click pins a data tip on the point of the line, the arrows move it along the line
  const tipAt = ([index, x, y]: [number, number, number]) => {
    const wait = `t0=tic; tip=[]; while toc(t0)<10, tip=findall(f,'Type','datatip'); if numel(tip)==1 && tip.DataIndex==${index}, break; end; pause(0.1); end`;
    return run(
      `${wait}; asserts.isequal(numel(tip),1); asserts.isequal(tip.Parent,h); asserts.isequal([tip.DataIndex tip.X tip.Y],[${index} ${x} ${y}])`
    );
  };
  await page.mouse.click(box.x + box.width / 2, box.y + box.height / 2);
  await tipAt([2, 5, 5]);
  await show();
  await figure.press('ArrowRight');
  await tipAt([3, 10, 10]);
  await show();
  await figure.press('ArrowLeft');
  await tipAt([2, 5, 5]);
  await show();
  const separator = inspector.getByRole('separator', { name: 'Properties width' });
  const previous = Number(await separator.getAttribute('aria-valuenow'));
  await separator.focus();
  await separator.press('ArrowLeft');
  await expect(separator).toHaveAttribute('aria-valuenow', String(previous + 10));
  await expect
    .poll(() =>
      page.evaluate(() => JSON.parse(localStorage.getItem('nelson.figure.workspace.v1') ?? '{}'))
    )
    .toEqual(expect.objectContaining({ properties: true, details: true, width: previous + 10 }));
  await page.reload();
  await page.getByRole('tab', { name: 'Command Window', exact: true }).click();
  await expect(page.locator('.console-host').first()).toContainText('connected:', {
    timeout: 120000,
  });
  await run(
    "close('all'); f=figure('Name','Workspace enhancements','WindowStyle','docked'); plot(1:3)"
  );
  await show();
  // a newly mounted figure always starts with its inspector closed: only its width is kept
  await expect(figure.getByRole('complementary', { name: 'Figure properties' })).toHaveCount(0);
  await figure.getByRole('button', { name: 'Properties', exact: true }).click();
  await expect(figure.getByRole('complementary', { name: 'Figure properties' })).toBeVisible();
  await expect(figure.getByLabel('Figure navigation', { exact: true })).toBeVisible();
  await expect(figure.locator('.figure-workspace-status')).toBeVisible();
  await expect(figure.getByRole('separator', { name: 'Properties width' })).toHaveAttribute(
    'aria-valuenow',
    String(previous + 10)
  );
}
//=============================================================================
