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
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({
  execute: vi.fn(),
  refreshNative: vi.fn(),
  capabilities: { nflow: true },
}));
//=============================================================================
vi.mock('../../src/components/useMenuDismiss', () => ({ useMenuDismiss: vi.fn() }));
vi.mock('../../src/desktop/desktop', () => ({
  getDockApi: () => ({ activePanel: { id: 'console' } }),
  listOpenPanels: () => [{ id: 'console', title: 'Console' }],
  subscribeDock: () => () => undefined,
}));
vi.mock('../../src/desktop/recentFiles', () => ({ getRecentFiles: () => ['C:/work/demo.m'] }));
vi.mock('../../src/desktop/layout', () => ({ listNamedLayouts: () => ['compact'] }));
vi.mock('../../src/desktop/actions', () => ({
  desktopActions: () => [
    { id: 'view.toolbar', title: 'Toolbar', category: 'View' },
    { id: 'theme.dark', title: 'Dark', category: 'Theme' },
    { id: 'layout.reset', title: 'Reset', category: 'Layout' },
  ],
  executeDesktopAction: mocks.execute,
}));
vi.mock('../../src/desktop/shellState', () => ({ useShellVisibility: () => ({}) }));
vi.mock('../../src/desktop/menuKeyboard', () => ({ handleMenuKeyDown: vi.fn() }));
vi.mock('../../src/desktop/capabilities', () => ({
  getDesktopCapabilities: () => mocks.capabilities,
  subscribeDesktopCapabilities: () => () => undefined,
}));
vi.mock('../../src/desktop/nativeMenu', () => ({
  installNelsonNativeMenu: vi.fn(() => () => undefined),
  isNativeMenuAvailable: () => false,
  refreshNelsonNativeMenu: mocks.refreshNative,
}));
vi.mock('../../src/i18n', () => ({ t: (text: string) => text }));
vi.mock('../../src/components/MenuContents', () => ({
  FileMenu: ({ run, recent }: { run: (id: string) => void; recent: string[] }) => (
    <button onClick={() => run(`recent:${recent[0]}`)}>File action</button>
  ),
  EditMenu: ({ run }: { run: (id: string) => void }) => (
    <button onClick={() => run('edit.selectAll')}>Edit action</button>
  ),
  ViewMenu: ({ run }: { run: (id: string) => void }) => (
    <button onClick={() => run('view.toolbar')}>View action</button>
  ),
  WindowMenu: ({ run }: { run: (id: string) => void }) => (
    <button onClick={() => run('window.terminal')}>Window action</button>
  ),
  HelpMenu: ({ run }: { run: (id: string) => void }) => (
    <button onClick={() => run('help.about')}>Help action</button>
  ),
}));
import { MenuBar } from '../../src/components/MenuBar';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  for (let i = 0; i < 4; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function topMenu(name: string): HTMLButtonElement {
  return host.querySelector<HTMLButtonElement>(`.menubar__item[data-menu="${name}"] > button`)!;
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
//=============================================================================
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('MenuBar', () => {
  it('opens desktop menus, executes actions, and supports keyboard menu traversal', async () => {
    await act(async () => root.render(<MenuBar />));
    await flush();

    act(() => topMenu('file').click());
    expect(host.textContent).toContain('File action');
    act(() =>
      Array.from(host.querySelectorAll('button'))
        .find((item) => item.textContent === 'File action')!
        .click()
    );
    expect(mocks.execute).toHaveBeenCalledWith('recent:C:/work/demo.m');
    expect(host.textContent).not.toContain('File action');

    act(() => topMenu('edit').click());
    const menubar = host.querySelector('.menubar')!;
    act(() =>
      menubar.dispatchEvent(new KeyboardEvent('keydown', { key: 'ArrowRight', bubbles: true }))
    );
    expect(topMenu('view').getAttribute('aria-expanded')).toBe('true');
    act(() =>
      menubar.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', bubbles: true }))
    );
    expect(topMenu('view').getAttribute('aria-expanded')).toBe('false');
  });
});
//=============================================================================
