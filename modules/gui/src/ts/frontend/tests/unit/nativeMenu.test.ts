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
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest';
import {
  installNativeMenu,
  isNativeMenuAvailable,
  nativeMenuPlacement,
  nativeMenusFor,
  publishNativeMenu,
  refreshNativeMenu,
  type NativeMenu,
  type NativeMenuDescriptor,
} from '@nelson/native-menu';
import { desktopUsesNativeMenu, nelsonNativeMenuDescriptor } from '../../src/desktop/nativeMenu';
import { useNativeMenu } from '../../src/desktop/useNativeMenu';
import { setDesktopCapabilities } from '../../src/desktop/capabilities';
import { setActiveScheme } from '../../src/desktop/theme';
import { layoutStorageKeys, listNamedLayouts } from '../../src/desktop/layout';
//=============================================================================
const descriptor: NativeMenuDescriptor = {
  menus: [{ label: 'Application', items: [{ label: 'Run', action: 'run' }] }],
};
//=============================================================================
function setMessageHandler(postMessage: ReturnType<typeof vi.fn>): void {
  Object.defineProperty(window, 'webkit', {
    configurable: true,
    value: { messageHandlers: { webuiNativeMenu: { postMessage } } },
  });
}
//=============================================================================
beforeEach(() => {
  const entries = new Map<string, string>();
  Object.defineProperty(window, 'localStorage', {
    configurable: true,
    value: {
      clear: () => entries.clear(),
      getItem: (key: string) => entries.get(key) ?? null,
      removeItem: (key: string) => entries.delete(key),
      setItem: (key: string, value: string) => entries.set(key, value),
    },
  });
});
//=============================================================================
// a host that shows the menus in a bar of the window
function setWindowHost(postMessage: ReturnType<typeof vi.fn>): void {
  Object.defineProperty(window, 'webuiNativeMenu', {
    configurable: true,
    value: { placement: 'window', postMessage },
  });
}
//=============================================================================
afterEach(() => {
  Reflect.deleteProperty(window, 'webkit');
  Reflect.deleteProperty(window, 'webuiNativeMenu');
  Reflect.deleteProperty(window, 'localStorage');
  vi.useRealTimers();
});
//=============================================================================
describe('native menu bridge', () => {
  test('keeps the HTML fallback when the WebKit handler is absent', () => {
    expect(isNativeMenuAvailable()).toBe(false);
    expect(nativeMenuPlacement()).toBeNull();
    expect(publishNativeMenu(descriptor)).toBe(false);
  });

  test('tells the menu bar of the system from a bar in the window', () => {
    setMessageHandler(vi.fn());
    expect(nativeMenuPlacement()).toBe('system');
    setWindowHost(vi.fn());
    expect(nativeMenuPlacement()).toBe('window');
    expect(isNativeMenuAvailable()).toBe(true);
  });

  test('gives a bar in the window the scheme and no menu of the application', () => {
    const postMessage = vi.fn();
    setWindowHost(postMessage);
    const menus = [
      { label: 'Application', items: [{ label: 'Hide', role: 'hide' as const }] },
      { label: 'File', items: [{ label: 'Open', action: 'open', shortcut: 'cmd+o' }] },
    ];
    expect(publishNativeMenu({ menus, scheme: 'dark' })).toBe(true);
    expect(postMessage).toHaveBeenCalledWith({ type: 'set', scheme: 'dark', menus: [menus[1]] });
    // only the menu of the application: the bar has no menu left
    expect(publishNativeMenu({ menus: [menus[0]] })).toBe(true);
    expect(postMessage).toHaveBeenLastCalledWith({ type: 'set', menus: [] });
  });

  test('gives the menu bar of the system every menu and no scheme', () => {
    const postMessage = vi.fn();
    setMessageHandler(postMessage);
    expect(publishNativeMenu({ ...descriptor, scheme: 'dark' })).toBe(true);
    expect(postMessage).toHaveBeenCalledWith({ type: 'set', menus: descriptor.menus });
  });

  test('gives each host its own items and no stray separator', () => {
    const menus: NativeMenu[] = [
      { label: 'Application', items: [{ label: 'Quit', action: 'exit' }] },
      {
        label: 'File',
        items: [
          { separator: true },
          { label: 'Open', action: 'open' },
          { separator: true },
          { separator: true },
          {
            label: 'Recent',
            items: [
              { label: 'a.m', action: 'a' },
              { separator: true },
              { label: 'Clear', action: 'clear', only: 'system' },
            ],
          },
          { separator: true },
          { label: 'Exit', action: 'exit', only: 'window' },
        ],
      },
      { label: 'Window', only: 'system', items: [{ label: 'Zoom', role: 'zoom' }] },
    ];
    expect(nativeMenusFor(menus, 'window')).toEqual([
      {
        label: 'File',
        items: [
          { label: 'Open', action: 'open' },
          { separator: true },
          { label: 'Recent', items: [{ label: 'a.m', action: 'a' }] },
          { separator: true },
          { label: 'Exit', action: 'exit' },
        ],
      },
    ]);
    expect(nativeMenusFor(menus, 'system')).toEqual([
      { label: 'Application', items: [{ label: 'Quit', action: 'exit' }] },
      {
        label: 'File',
        items: [
          { label: 'Open', action: 'open' },
          { separator: true },
          {
            label: 'Recent',
            items: [
              { label: 'a.m', action: 'a' },
              { separator: true },
              { label: 'Clear', action: 'clear' },
            ],
          },
        ],
      },
      { label: 'Window', items: [{ label: 'Zoom', role: 'zoom' }] },
    ]);
  });

  test('tells only a bar in the window that the page keeps its size', () => {
    const postMessage = vi.fn();
    setWindowHost(postMessage);
    expect(publishNativeMenu({ ...descriptor, keepPageSize: true })).toBe(true);
    expect(postMessage).toHaveBeenLastCalledWith({ type: 'set', keepPageSize: true, menus: [] });
    expect(publishNativeMenu(descriptor)).toBe(true);
    expect(postMessage).toHaveBeenLastCalledWith({ type: 'set', menus: [] });
    Reflect.deleteProperty(window, 'webuiNativeMenu');
    setMessageHandler(postMessage);
    expect(publishNativeMenu({ ...descriptor, keepPageSize: true })).toBe(true);
    expect(postMessage).toHaveBeenLastCalledWith({ type: 'set', menus: descriptor.menus });
  });

  test('publishes descriptors and forwards native actions', async () => {
    vi.useFakeTimers();
    const postMessage = vi.fn();
    const execute = vi.fn();
    setMessageHandler(postMessage);

    const removeListeners = installNativeMenu(() => descriptor, execute);
    expect(postMessage).toHaveBeenCalledWith({ type: 'set', ...descriptor });

    window.dispatchEvent(
      new CustomEvent('webui:native-menu-action', { detail: { action: 'run' } })
    );
    expect(execute).toHaveBeenCalledWith('run');
    await vi.runAllTimersAsync();
    expect(postMessage).toHaveBeenCalledTimes(2);

    removeListeners();
    window.dispatchEvent(
      new CustomEvent('webui:native-menu-action', { detail: { action: 'ignored' } })
    );
    expect(execute).toHaveBeenCalledTimes(1);
  });

  test('tells the menu bar of the system each time, a bar in the window of changes only', () => {
    const postMessage = vi.fn();
    setMessageHandler(postMessage);
    const removeSystem = installNativeMenu(() => descriptor, vi.fn());
    // the menu bar of the system is shared: another window may have changed it
    expect(refreshNativeMenu()).toBe(true);
    expect(postMessage).toHaveBeenCalledTimes(2);
    removeSystem();
    Reflect.deleteProperty(window, 'webkit');
    expect(refreshNativeMenu()).toBe(false);

    postMessage.mockClear();
    setWindowHost(postMessage);
    let label = 'Run';
    const removeWindow = installNativeMenu(
      () => ({
        menus: [...descriptor.menus, { label: 'File', items: [{ label, action: 'run' }] }],
      }),
      vi.fn()
    );
    expect(postMessage).toHaveBeenCalledTimes(1);
    expect(refreshNativeMenu()).toBe(true);
    expect(postMessage).toHaveBeenCalledTimes(1);
    label = 'Stop';
    refreshNativeMenu();
    expect(postMessage).toHaveBeenCalledTimes(2);
    expect(postMessage).toHaveBeenLastCalledWith({
      type: 'set',
      menus: [{ label: 'File', items: [{ label: 'Stop', action: 'run' }] }],
    });
    removeWindow();
    label = 'Run';
    refreshNativeMenu();
    expect(postMessage).toHaveBeenCalledTimes(2);
  });

  test('looks again at the menus of a bar in the window when the user may have changed them', async () => {
    vi.useFakeTimers();
    const postMessage = vi.fn();
    setWindowHost(postMessage);
    let label = 'Run';
    const describeMenus = vi.fn(() => ({
      menus: [...descriptor.menus, { label: 'File', items: [{ label, action: 'run' }] }],
    }));
    const remove = installNativeMenu(describeMenus, vi.fn());
    expect(describeMenus).toHaveBeenCalledTimes(1);

    // while the user types nothing is read; once they stop, the menus are read once
    label = 'Stop';
    for (let key = 0; key < 5; key++) {
      window.dispatchEvent(new KeyboardEvent('keyup', { key: 'a' }));
      await vi.advanceTimersByTimeAsync(100);
    }
    expect(describeMenus).toHaveBeenCalledTimes(1);
    await vi.advanceTimersByTimeAsync(200);
    expect(describeMenus).toHaveBeenCalledTimes(2);
    expect(postMessage).toHaveBeenCalledTimes(2);

    // a click that changes nothing: read once, the host hears nothing
    window.dispatchEvent(new Event('pointerup'));
    await vi.advanceTimersByTimeAsync(300);
    expect(describeMenus).toHaveBeenCalledTimes(3);
    expect(postMessage).toHaveBeenCalledTimes(2);

    // the user goes for the bar: read at once
    label = 'Run';
    document.documentElement.dispatchEvent(new Event('pointerleave'));
    expect(postMessage).toHaveBeenCalledTimes(3);
    label = 'Stop';
    window.dispatchEvent(new KeyboardEvent('keydown', { key: 'Alt' }));
    expect(postMessage).toHaveBeenCalledTimes(4);
    window.dispatchEvent(new KeyboardEvent('keydown', { key: 'a' }));
    expect(describeMenus).toHaveBeenCalledTimes(5);

    remove();
    label = 'Run';
    window.dispatchEvent(new Event('pointerup'));
    document.documentElement.dispatchEvent(new Event('pointerleave'));
    await vi.advanceTimersByTimeAsync(300);
    expect(describeMenus).toHaveBeenCalledTimes(5);
    expect(vi.getTimerCount()).toBe(0);
  });

  test('reads nothing after the inputs of the user for the menu bar of the system', async () => {
    vi.useFakeTimers();
    const postMessage = vi.fn();
    setMessageHandler(postMessage);
    const describeMenus = vi.fn(() => descriptor);
    const remove = installNativeMenu(describeMenus, vi.fn());
    window.dispatchEvent(new Event('pointerup'));
    document.documentElement.dispatchEvent(new Event('pointerleave'));
    await vi.advanceTimersByTimeAsync(300);
    expect(describeMenus).toHaveBeenCalledTimes(1);
    remove();
  });
});
//=============================================================================
describe('Nelson native menu', () => {
  test('describes standard macOS and application menus', () => {
    const menu = nelsonNativeMenuDescriptor();
    expect(menu.menus.map((entry) => entry.label)).toEqual([
      'Nelson',
      'File',
      'Edit',
      'View',
      'Window',
      'Help',
    ]);
    expect(menu.menus[0]?.items).toContainEqual(
      expect.objectContaining({ label: 'Quit Nelson', action: 'file.exit', shortcut: 'cmd+q' })
    );
    expect(menu.menus[0]?.items).toContainEqual(
      expect.objectContaining({ label: 'Hide Nelson', role: 'hide' })
    );
    const help = menu.menus.find((entry) => entry.label === 'Help');
    expect(help?.items).toContainEqual(
      expect.objectContaining({ label: 'Examples', action: 'help.examples' })
    );
    expect(help?.items).toContainEqual(
      expect.objectContaining({ label: 'Modules Registry', action: 'help.modulesRegistry' })
    );
  });

  test('uses the native bar of any host that has one', () => {
    expect(desktopUsesNativeMenu()).toBe(false);
    setWindowHost(vi.fn());
    expect(desktopUsesNativeMenu()).toBe(true);
    Reflect.deleteProperty(window, 'webuiNativeMenu');
    setMessageHandler(vi.fn());
    expect(desktopUsesNativeMenu()).toBe(true);
  });

  test('lists Exit and About in File and Help for a bar in the window only', () => {
    const { menus } = nelsonNativeMenuDescriptor();
    const labels = (shown: NativeMenu[], name: string) =>
      shown.find((menu) => menu.label === name)?.items.map((item) => item.label);
    const inWindow = nativeMenusFor(menus, 'window');
    expect(inWindow.map((menu) => menu.label)).toEqual(['File', 'Edit', 'View', 'Window', 'Help']);
    expect(labels(inWindow, 'File')?.slice(-2)).toEqual([undefined, 'Exit']);
    expect(labels(inWindow, 'Help')?.slice(-2)).toEqual([undefined, 'About Nelson']);
    // the menu bar of the system has them in the menu of the application
    const inSystem = nativeMenusFor(menus, 'system');
    expect(labels(inSystem, 'File')).not.toContain('Exit');
    expect(labels(inSystem, 'File')?.slice(-1)).toEqual(['Recent Files']);
    expect(labels(inSystem, 'Help')).not.toContain('About Nelson');
    expect(labels(inSystem, 'Nelson')).toContain('About Nelson');
  });

  test('offers every kind of new file and the removal of a saved layout', () => {
    // read once first: the first read sets the version of the stored layouts
    expect(listNamedLayouts()).toEqual([]);
    localStorage.setItem(layoutStorageKeys.named, JSON.stringify({ Mine: {} }));
    const { menus } = nelsonNativeMenuDescriptor();
    const file = menus.find((menu) => menu.label === 'File');
    const created = file?.items.find((item) => item.label === 'New')?.items;
    expect(created?.map((item) => item.action)).toEqual([
      'file.newScript',
      'file.newNotebook',
      'file.newFunction',
      'file.newFigure',
    ]);
    const view = menus.find((menu) => menu.label === 'View');
    const layout = view?.items.find((item) => item.label === 'Layout')?.items ?? [];
    expect(layout).toContainEqual(
      expect.objectContaining({ label: 'Mine', action: 'layout.named:Mine' })
    );
    expect(layout.slice(-2)).toEqual([
      { separator: true },
      expect.objectContaining({ label: 'Remove layout Mine', action: 'layout.remove:Mine' }),
    ]);
  });

  test('gives a bar in the window the colors of the desktop and follows them', async () => {
    const postMessage = vi.fn();
    setWindowHost(postMessage);
    setActiveScheme('light');
    const host = document.createElement('div');
    const root = createRoot(host);
    const execute = vi.fn();
    function Bar(): null {
      useNativeMenu(true, () => nelsonNativeMenuDescriptor(), execute);
      return null;
    }
    await act(() => root.render(createElement(Bar)));
    // the window keeps its size: the page gives the bar its height
    expect(postMessage).toHaveBeenLastCalledWith({
      type: 'set',
      scheme: 'light',
      menus: nativeMenusFor(nelsonNativeMenuDescriptor().menus, 'window'),
    });
    setActiveScheme('dark');
    await act(() => root.render(createElement(Bar)));
    expect(postMessage).toHaveBeenLastCalledWith(expect.objectContaining({ scheme: 'dark' }));
    window.dispatchEvent(
      new CustomEvent('webui:native-menu-action', { detail: { action: 'help.about' } })
    );
    expect(execute).toHaveBeenCalledWith('help.about');
    await act(() => root.unmount());
    setActiveScheme('light');
  });

  test('adds the package manager to Window when nmm_gui is available', () => {
    setDesktopCapabilities({ nflow: false, packageManager: true });
    const menu = nelsonNativeMenuDescriptor();
    expect(menu.menus.map((entry) => entry.label)).toEqual([
      'Nelson',
      'File',
      'Edit',
      'View',
      'Window',
      'Help',
    ]);
    const windowMenu = menu.menus.find((entry) => entry.label === 'Window');
    expect(windowMenu?.items).toContainEqual(
      expect.objectContaining({ label: 'Package Manager', action: 'tools.packageManager' })
    );
    setDesktopCapabilities({ nflow: false, packageManager: false });
  });
});
//=============================================================================
