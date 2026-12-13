//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act, createElement } from 'react';
import { createRoot } from 'react-dom/client';
import { afterEach, expect, it, vi } from 'vitest';
import {
  figureNativeMenuDescriptor,
  figureUsesNativeMenu,
  nativeMenuHandle,
  useFigureNativeMenu,
} from '../../src/panels/figureNativeMenu';
import { setActiveScheme } from '../../src/desktop/theme';
import type { MenuNode } from '../../src/rpc/types';
//=============================================================================
const menus: MenuNode[] = [
  {
    handle: 10,
    text: '&File',
    children: [
      { handle: 11, text: '&Open...', accelerator: 'O' },
      { handle: 12, text: 'Save && Close', separator: true, disabled: true },
      {
        handle: 13,
        text: 'Recent',
        children: [{ handle: 14, text: 'a.fig', checked: true }],
      },
    ],
  },
  { handle: 20, text: 'Mine' },
];
//=============================================================================
// a figure window whose menus are `list`
function mountWindow(active: boolean, onSelect: (handle: number) => void) {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  const root = createRoot(document.createElement('div'));
  function Window({ list }: { list: MenuNode[] }) {
    useFigureNativeMenu(active, list, onSelect);
    return null;
  }
  return {
    show: (list: MenuNode[]) => act(() => root.render(createElement(Window, { list }))),
    close: () => act(() => root.unmount()),
  };
}
const select = (action: string) =>
  window.dispatchEvent(new CustomEvent('webui:native-menu-action', { detail: { action } }));
//=============================================================================
afterEach(() => {
  vi.unstubAllGlobals();
  vi.useRealTimers();
  setActiveScheme('light');
});
//=============================================================================
it('starts with the menu of the application, then one menu per menu of the bar', () => {
  const descriptor = figureNativeMenuDescriptor(menus);
  expect(descriptor.menus.map((menu) => menu.label)).toEqual(['Nelson', 'File', 'Mine']);
  expect(descriptor.menus[0].items.map((item) => item.role)).toEqual([
    'hide',
    'hideOthers',
    'showAll',
  ]);
});
//=============================================================================
it('gives each item its handle, state, shortcut and separator', () => {
  const file = figureNativeMenuDescriptor(menus).menus[1].items;
  expect(file).toEqual([
    { label: 'Open...', enabled: true, action: '11', shortcut: 'cmd+o' },
    { separator: true },
    { label: 'Save & Close', enabled: false, action: '12' },
    {
      label: 'Recent',
      enabled: true,
      items: [{ label: 'a.fig', enabled: true, action: '14', checked: true }],
    },
  ]);
});
//=============================================================================
it('lists a menu of the bar without children as its own item', () => {
  expect(figureNativeMenuDescriptor(menus).menus[2].items).toEqual([
    { label: 'Mine', enabled: true, action: '20' },
  ]);
});
//=============================================================================
it('draws no line above the first item of a menu', () => {
  const descriptor = figureNativeMenuDescriptor([
    { handle: 1, text: 'Top', children: [{ handle: 2, text: 'First', separator: true }] },
  ]);
  expect(descriptor.menus[1].items).toEqual([{ label: 'First', enabled: true, action: '2' }]);
});
//=============================================================================
it('keeps the menu of the application for a figure without menus', () => {
  expect(figureNativeMenuDescriptor([]).menus.map((menu) => menu.label)).toEqual(['Nelson']);
});
//=============================================================================
it('reads the handle of an action, negative for a menu the window runs', () => {
  expect(nativeMenuHandle('42')).toBe(42);
  expect(nativeMenuHandle('-3')).toBe(-3);
  expect(nativeMenuHandle('file.exit')).toBeNull();
  expect(nativeMenuHandle('')).toBeNull();
});
//=============================================================================
it('uses the menu bar of the system only for a figure window of a host that has one', () => {
  expect(figureUsesNativeMenu(true)).toBe(false);
  vi.stubGlobal('webkit', { messageHandlers: { webuiNativeMenu: { postMessage: vi.fn() } } });
  expect(figureUsesNativeMenu(true)).toBe(true);
  expect(figureUsesNativeMenu(false)).toBe(false);
});
//=============================================================================
it('uses the bar of the window for a figure window of a host that has one', () => {
  vi.stubGlobal('webuiNativeMenu', { placement: 'window', postMessage: vi.fn() });
  expect(figureUsesNativeMenu(true)).toBe(true);
  expect(figureUsesNativeMenu(false)).toBe(false);
});
//=============================================================================
it('gives the colors of the figure window with its menus', () => {
  expect(figureNativeMenuDescriptor(menus).scheme).toBeUndefined();
  expect(figureNativeMenuDescriptor(menus, 'dark').scheme).toBe('dark');
});
//=============================================================================
it('publishes to a bar in the window the menus of the figure and its colors', async () => {
  const postMessage = vi.fn();
  vi.stubGlobal('webuiNativeMenu', { placement: 'window', postMessage });
  const figure = mountWindow(true, vi.fn());
  figure.show(menus);
  // no menu of the application in a bar of the window, and a page that keeps its size:
  // Position is the drawing area
  expect(postMessage).toHaveBeenLastCalledWith({
    type: 'set',
    scheme: 'light',
    keepPageSize: true,
    menus: figureNativeMenuDescriptor(menus).menus.slice(1),
  });
  // the bar follows the colors of the window
  const published = postMessage.mock.calls.length;
  await act(() => setActiveScheme('dark'));
  expect(postMessage).toHaveBeenCalledTimes(published + 1);
  expect(postMessage).toHaveBeenLastCalledWith(expect.objectContaining({ scheme: 'dark' }));
  // MenuBar 'none' without menus of the user: the bar has no menu left
  figure.show([]);
  expect(postMessage).toHaveBeenLastCalledWith({
    type: 'set',
    scheme: 'dark',
    keepPageSize: true,
    menus: [],
  });
  figure.close();
});
//=============================================================================
it('publishes the menus of a figure window and runs the item the system selects', async () => {
  vi.useFakeTimers();
  const postMessage = vi.fn();
  vi.stubGlobal('webkit', { messageHandlers: { webuiNativeMenu: { postMessage } } });
  const onSelect = vi.fn();
  const figure = mountWindow(true, onSelect);
  figure.show(menus);
  expect(postMessage).toHaveBeenLastCalledWith({
    type: 'set',
    menus: figureNativeMenuDescriptor(menus).menus,
  });
  select('11');
  expect(onSelect).toHaveBeenCalledWith(11);
  select('file.exit');
  expect(onSelect).toHaveBeenCalledTimes(1);
  await vi.runAllTimersAsync();
  // other menus are published; the same ones are not
  const published = postMessage.mock.calls.length;
  const other: MenuNode[] = [{ handle: 30, text: 'Other' }];
  figure.show(other);
  expect(postMessage).toHaveBeenCalledTimes(published + 1);
  expect(postMessage).toHaveBeenLastCalledWith({
    type: 'set',
    menus: figureNativeMenuDescriptor(other).menus,
  });
  figure.show(other);
  expect(postMessage).toHaveBeenCalledTimes(published + 1);
  figure.close();
  select('30');
  expect(onSelect).toHaveBeenCalledTimes(1);
});
//=============================================================================
it('publishes nothing for a figure that keeps its bar in the page', () => {
  const postMessage = vi.fn();
  vi.stubGlobal('webkit', { messageHandlers: { webuiNativeMenu: { postMessage } } });
  const onSelect = vi.fn();
  const figure = mountWindow(false, onSelect);
  figure.show(menus);
  select('11');
  expect(postMessage).not.toHaveBeenCalled();
  expect(onSelect).not.toHaveBeenCalled();
  figure.close();
});
//=============================================================================
