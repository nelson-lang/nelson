//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// NFlow on a host that shows the menus in a native bar of its window, as the
// Windows host does: the page gives the host the menus of its menu bar, hides
// its title bar and runs the items the host sends back.
//=============================================================================
import { type Page } from '@playwright/test';
import { test, expect } from '../fixtures/webui-mock.js';
import { AppPage } from '../pages/AppPage.js';
import { CanvasEditor } from '../pages/CanvasEditor.js';
//=============================================================================
interface SentItem {
  label?: string;
  action?: string;
  enabled?: boolean;
  separator?: boolean;
  shortcut?: string;
  items?: SentItem[];
}
interface SentBar {
  type: string;
  scheme?: string;
  keepPageSize?: boolean;
  menus: { label: string; items: SentItem[] }[];
}
//=============================================================================
// the last menus the page gave its host
async function shownBar(page: Page): Promise<SentBar> {
  return page.evaluate(
    () => (window as unknown as { __nativeMenuSent: SentBar[] }).__nativeMenuSent.at(-1) as SentBar
  );
}
//=============================================================================
async function shownItem(page: Page, menu: string, action: string): Promise<SentItem | undefined> {
  const bar = await shownBar(page);
  return bar.menus
    .find((entry) => entry.label === menu)
    ?.items.find((item) => item.action === action);
}
//=============================================================================
// what the host does when the user picks an item of the bar
async function pick(page: Page, action: string): Promise<void> {
  await page.evaluate((picked) => {
    window.dispatchEvent(
      new CustomEvent('webui:native-menu-action', { detail: { action: picked } })
    );
  }, action);
}
//=============================================================================
test.describe('Menus in a native bar of the window', () => {
  test.beforeEach(async ({ mockPage: page }) => {
    await page.addInitScript(() => {
      const sent: unknown[] = [];
      const host = window as unknown as Record<string, unknown>;
      host.__nativeMenuSent = sent;
      host.webuiNativeMenu = {
        placement: 'window',
        postMessage: (message: unknown) => sent.push(message),
      };
    });
  });

  test('gives the host the menus of the page and hides the title bar', async ({
    mockPage: page,
  }) => {
    await new AppPage(page).open();

    await expect(page.locator('.titlebar')).toBeHidden();
    await expect
      .poll(async () => (await shownBar(page)).menus.map((menu) => menu.label))
      .toEqual(['File', 'Edit', 'View', 'Simulation', 'Help']);
    const bar = await shownBar(page);
    expect(bar.type).toBe('set');
    // the window keeps its size: the page gives the bar its height
    expect(bar.keepPageSize).toBeUndefined();
    expect(bar.scheme).toBe('light');
    expect(bar.menus[0].items[0]).toEqual({
      label: 'New',
      enabled: true,
      action: 'new',
      shortcut: 'Ctrl+N',
    });
    expect(bar.menus[0].items.find((item) => item.label === 'Open Recent')?.items).toBeDefined();
    expect(bar.menus[3].items.map((item) => item.action ?? '-')).toEqual([
      'run',
      'pause',
      'stop',
      'reset',
      '-',
      'simulationSettings',
    ]);

    // the bar takes the colors of the page
    await page.evaluate(() => document.documentElement.setAttribute('data-theme', 'dark'));
    await expect.poll(async () => (await shownBar(page)).scheme).toBe('dark');
  });

  test('runs the simulation from the bar and follows its state', async ({ mockPage: page }) => {
    const app = new AppPage(page);
    await app.open();
    const editor = new CanvasEditor(page);
    await editor.insertBlock('Sin', { x: 180, y: 200 });
    await editor.insertBlock('Scope', { x: 430, y: 200 });

    expect((await shownItem(page, 'Simulation', 'run'))?.enabled).toBe(true);
    expect((await shownItem(page, 'Simulation', 'pause'))?.enabled).toBe(false);

    await pick(page, 'run');
    await expect(page.locator('#playPauseBtn')).toHaveAttribute('data-action', 'pause', {
      timeout: 10_000,
    });
    await expect
      .poll(async () => (await shownItem(page, 'Simulation', 'run'))?.enabled)
      .toBe(false);
    expect((await shownItem(page, 'Simulation', 'pause'))?.enabled).toBe(true);
    expect((await shownItem(page, 'Simulation', 'stop'))?.enabled).toBe(true);

    await pick(page, 'stop');
    await expect(page.locator('#playPauseBtn')).toHaveAttribute('data-action', 'run', {
      timeout: 10_000,
    });
    await expect.poll(async () => (await shownItem(page, 'Simulation', 'run'))?.enabled).toBe(true);
    expect((await shownItem(page, 'Simulation', 'stop'))?.enabled).toBe(false);
  });

  test('enables the help of the selected block as the selection changes', async ({
    mockPage: page,
  }) => {
    const app = new AppPage(page);
    await app.open();
    expect((await shownItem(page, 'Help', 'selectedBlockHelp'))?.enabled).toBe(false);

    // a block is selected: the page looks at its menus again once the input stops
    const editor = new CanvasEditor(page);
    await editor.insertBlock('Gain', { x: 260, y: 200 });
    await page.locator('#blockLayer > *').first().click();
    await expect
      .poll(async () => (await shownItem(page, 'Help', 'selectedBlockHelp'))?.enabled)
      .toBe(true);

    // an empty place of the diagram, clear of the inspector that opened
    await page.locator('#svgCanvas').click({ position: { x: 150, y: 450 } });
    await expect
      .poll(async () => (await shownItem(page, 'Help', 'selectedBlockHelp'))?.enabled)
      .toBe(false);
  });
});
//=============================================================================
