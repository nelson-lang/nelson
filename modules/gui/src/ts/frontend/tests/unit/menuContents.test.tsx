//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act } from 'react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { createRoot, type Root } from 'react-dom/client';
import type { NativeMenuItem } from '@nelson/native-menu';
import { MenuContents, pageMenuRows } from '../../src/components/MenuContents';
import { desktopActions } from '../../src/desktop/actions';
import { addRecentFile, clearRecentFiles } from '../../src/desktop/recentFiles';
import {
  nelsonNativeMenuDescriptor,
  nelsonPageMenus,
  shortcutText,
} from '../../src/desktop/nativeMenu';
//=============================================================================
let container: HTMLDivElement;
let root: Root;
beforeEach(() => {
  container = document.createElement('div');
  document.body.appendChild(container);
  root = createRoot(container);
});
afterEach(() => {
  act(() => root.unmount());
  container.remove();
  clearRecentFiles();
});
//=============================================================================
// the rows of a menu as short texts: '-' a rule, '[label]' a section, else the label
function texts(items: NativeMenuItem[]): string[] {
  return pageMenuRows(items).map((row) =>
    row.kind === 'rule' ? '-' : row.kind === 'section' ? `[${row.label}]` : (row.item.label ?? '')
  );
}
//=============================================================================
function pageMenu(label: string): NativeMenuItem[] {
  return nelsonPageMenus().find((menu) => menu.label === label)?.items ?? [];
}
//=============================================================================
function button(label: string): HTMLButtonElement {
  const found = [...container.querySelectorAll('button')].find(
    (entry) => entry.querySelector('.menu__label')?.textContent === label
  );
  if (!found) throw new Error(`no item ${label}`);
  return found;
}
//=============================================================================
describe('menu drawn by the page from the descriptor', () => {
  it('lists a submenu as a section between two rules', () => {
    const items: NativeMenuItem[] = [
      { label: 'New', items: [{ label: 'Script', action: 'a' }] },
      { separator: true },
      { label: 'Open', action: 'b' },
      { label: 'Recent', items: [{ label: 'One', action: 'c' }] },
      { separator: true },
      { label: 'Exit', action: 'd' },
    ];
    expect(texts(items)).toEqual([
      '[New]',
      'Script',
      '-',
      'Open',
      '-',
      '[Recent]',
      'One',
      '-',
      'Exit',
    ]);
  });

  it('leaves out a section with nothing to run and an item only the system runs', () => {
    const items: NativeMenuItem[] = [
      { label: 'Save', action: 'a' },
      { label: 'Recent', items: [{ label: 'Clear', action: 'b', enabled: false }] },
      { separator: true },
      { label: 'Hide', role: 'hide' },
      { label: 'Exit', action: 'c' },
    ];
    expect(texts(items)).toEqual(['Save', '-', 'Exit']);
  });

  it('draws the role, the check, the shortcut and the tooltip of an item', () => {
    const run = vi.fn();
    const items: NativeMenuItem[] = [
      { label: 'Plain', action: 'plain' },
      { label: 'Shown', action: 'shown', checked: true, shortcut: 'ctrl+2' },
      { label: 'Hidden', action: 'hidden', checked: false },
      { label: 'Dark', action: 'dark', checked: true, radio: true },
      { label: 'Light', action: 'light', checked: false, radio: true },
      { label: 'Gray', action: 'gray', enabled: false },
      { label: 'Open a.m', action: 'recent', tooltip: '/work/a.m' },
    ];
    act(() => root.render(<MenuContents items={items} run={run} />));

    expect(button('Plain').getAttribute('role')).toBe('menuitem');
    expect(button('Plain').hasAttribute('aria-checked')).toBe(false);
    expect(button('Plain').querySelector('.menu__check')).toBeNull();
    expect(button('Shown').getAttribute('role')).toBe('menuitemcheckbox');
    expect(button('Shown').getAttribute('aria-checked')).toBe('true');
    expect(button('Shown').querySelector('.menu__check .desktop-icon')).not.toBeNull();
    expect(button('Shown').querySelector('kbd')?.textContent).toBe(shortcutText('ctrl+2'));
    expect(button('Hidden').getAttribute('aria-checked')).toBe('false');
    expect(button('Hidden').querySelector('.menu__check .desktop-icon')).toBeNull();
    expect(button('Dark').getAttribute('role')).toBe('menuitemradio');
    expect(button('Dark').getAttribute('aria-checked')).toBe('true');
    expect(button('Light').getAttribute('aria-checked')).toBe('false');
    expect(button('Open a.m').title).toBe('/work/a.m');

    act(() => button('Shown').click());
    expect(run).toHaveBeenCalledWith('shown');
    // a grayed item does not run
    expect(button('Gray').disabled).toBe(true);
    act(() => button('Gray').click());
    expect(run).toHaveBeenCalledTimes(1);
  });

  it('writes a shortcut as the desktop writes its own', () => {
    expect(shortcutText('ctrl+2', false)).toBe('Ctrl+2');
    expect(shortcutText('ctrl+shift+p', false)).toBe('Ctrl+Shift+P');
    expect(shortcutText('alt+f4', false)).toBe('Alt+F4');
    expect(shortcutText('ctrl++', false)).toBe('Ctrl++');
    expect(shortcutText('f5', false)).toBe('F5');
    expect(shortcutText('shift+cmd+p', true)).toBe('⇧⌘P');
    expect(shortcutText('alt+cmd+h', true)).toBe('⌥⌘H');
    // every shortcut of an action comes back as the action gives it
    const withShortcut = desktopActions().filter((action) => action.shortcut);
    expect(withShortcut.length).toBeGreaterThan(0);
    const sent = nelsonNativeMenuDescriptor()
      .menus.flatMap((menu) => menu.items)
      .filter((item) => item.shortcut && item.action);
    for (const item of sent) {
      const action = withShortcut.find((entry) => entry.id === item.action);
      if (action) expect(shortcutText(item.shortcut ?? '')).toBe(action.shortcut);
    }
  });
});
//=============================================================================
describe('menus of the desktop drawn by the page', () => {
  it('are the menus of a bar in the window', () => {
    expect(nelsonPageMenus().map((menu) => menu.label)).toEqual([
      'File',
      'Edit',
      'View',
      'Window',
      'Help',
    ]);
    expect(texts(pageMenu('File'))).toEqual([
      '[New]',
      'New Script',
      'New Notebook',
      'New Function',
      'New Figure',
      '-',
      'Execute…',
      'Open in Editor…',
      'Import Data…',
      '-',
      'Change current directory…',
      'Display current directory',
      'Set Path…',
      '-',
      'Load Workspace…',
      'Save Workspace…',
      '-',
      'Exit',
    ]);
    expect(texts(pageMenu('Edit'))).toEqual([
      'Select All',
      '-',
      'Clear Command Window',
      'Clear Workspace',
      '-',
      'Preferences…',
    ]);
    expect(texts(pageMenu('Help'))).toEqual([
      'Documentation',
      'Examples',
      'Check for updates',
      '-',
      'Nelson website',
      'Modules Registry',
      'Bugs and Requests',
      '-',
      'About Nelson',
    ]);
  });

  it('lists the recent files with their path, then the item that clears them', () => {
    addRecentFile('/work/demo.m');
    const rows = pageMenuRows(pageMenu('File'));
    const at = rows.findIndex((row) => row.kind === 'section' && row.label === 'Recent Files');
    expect(rows[at - 1]).toEqual({ kind: 'rule' });
    expect(rows[at + 1]).toEqual({
      kind: 'item',
      item: expect.objectContaining({
        label: 'Open demo.m',
        action: 'recent:/work/demo.m',
        tooltip: '/work/demo.m',
      }),
    });
    expect(rows[at + 2]).toEqual({
      kind: 'item',
      item: expect.objectContaining({ label: 'Clear recent files', action: 'recent.clear' }),
    });
    expect(rows[at + 3]).toEqual({ kind: 'rule' });
  });

  it('draws the themes as a set of which one is chosen', () => {
    const rows = pageMenuRows(pageMenu('View'));
    const at = rows.findIndex((row) => row.kind === 'section' && row.label === 'Theme');
    const themes = rows
      .slice(at + 1)
      .flatMap((row) => (row.kind === 'item' && row.item.radio ? [row.item] : []));
    expect(themes.map((theme) => theme.label)).toEqual(['System', 'Light', 'Dark']);
    expect(themes.filter((theme) => theme.checked)).toHaveLength(1);
    // the panels are checked or not, each on its own
    const first = rows[0];
    expect(first.kind === 'item' && first.item.radio).toBeFalsy();
    expect(first.kind === 'item' && typeof first.item.checked).toBe('boolean');
  });
});
//=============================================================================
