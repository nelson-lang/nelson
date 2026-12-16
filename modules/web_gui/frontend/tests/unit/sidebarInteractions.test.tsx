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
  capabilities: { assistant: false, packageManager: false, packageUpdates: 0 },
  execute: vi.fn(),
  panelState: vi.fn((id: string) => ({ active: id === 'console', visible: id === 'console' })),
  wasm: false,
}));
//=============================================================================
vi.mock('../../src/components/DesktopIcon', () => ({
  DesktopIcon: ({ name }: { name: string }) => <span data-icon={name} />,
}));
vi.mock('../../src/components/useMenuDismiss', () => ({ useMenuDismiss: vi.fn() }));
vi.mock('../../src/desktop/actions', () => ({ executeDesktopAction: mocks.execute }));
vi.mock('../../src/desktop/capabilities', () => ({
  getDesktopCapabilities: () => mocks.capabilities,
  packageUpdatesBadge: (updates: number) => (updates > 9 ? '9+' : updates ? String(updates) : ''),
  subscribeDesktopCapabilities: () => () => undefined,
}));
vi.mock('../../src/desktop/desktop', () => ({
  getDockApi: () => ({ activePanel: { id: 'console' } }),
  listOpenPanels: () => [{ id: 'console' }],
  panelState: mocks.panelState,
  subscribeDock: () => () => undefined,
}));
vi.mock('../../src/desktop/menuKeyboard', () => ({
  handleMenuKeyDown: (event: React.KeyboardEvent, close: () => void) => {
    if (event.key === 'Escape') close();
  },
}));
vi.mock('../../src/desktop/panelTitles', () => ({ corePanelTitle: (id: string) => id }));
vi.mock('../../src/desktop/platform', () => ({
  isWasmRuntime: () => mocks.wasm,
  primaryShortcut: (key: string) => `Ctrl+${key}`,
}));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, left: unknown, right: unknown) =>
    text.replace('%1', String(left)).replace('%2', String(right)),
}));
import { Sidebar } from '../../src/components/Sidebar';
//=============================================================================
let host: HTMLDivElement;
let root: Root;
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.capabilities = { assistant: false, packageManager: false, packageUpdates: 0 };
  mocks.wasm = false;
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.clearAllMocks();
  vi.unstubAllGlobals();
});
//=============================================================================
describe('Sidebar interactions', () => {
  it('filters capability-gated panels and routes rail and overflow actions', async () => {
    await act(async () => root.render(<Sidebar />));
    expect(host.querySelector('[aria-label="assistant"]')).toBeNull();
    expect(host.querySelector('[aria-label="packages"]')).toBeNull();
    expect(host.querySelector('[aria-label="diagnostics"]')).toBeNull();

    act(() => host.querySelector<HTMLButtonElement>('[aria-label="console"]')?.click());
    expect(mocks.execute).toHaveBeenCalledWith('view.console');

    act(() => host.querySelector<HTMLButtonElement>('[aria-label="More panels"]')?.click());
    const menu = host.querySelector<HTMLElement>('[role="menu"]')!;
    expect(menu).not.toBeNull();
    act(() =>
      menu
        .querySelector<HTMLButtonElement>('[role="menuitemcheckbox"]:not([aria-checked="true"])')
        ?.click()
    );
    expect(mocks.execute).toHaveBeenCalledWith('view.files');
    expect(host.querySelector('[role="menu"]')).toBeNull();

    act(() => host.querySelector<HTMLButtonElement>('[aria-label="More panels"]')?.click());
    act(() =>
      host
        .querySelector<HTMLElement>('[role="menu"]')
        ?.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'Escape' }))
    );
    expect(host.querySelector('[role="menu"]')).toBeNull();
  });

  it('shows optional commands, update badges and the wasm diagnostics rail', async () => {
    mocks.capabilities = { assistant: true, packageManager: true, packageUpdates: 12 };
    await act(async () => root.render(<Sidebar />));
    expect(host.querySelector('[aria-label="assistant"]')).not.toBeNull();
    const packages = host.querySelector<HTMLButtonElement>(
      '[aria-label="packages (12 updates available)"]'
    );
    expect(packages).not.toBeNull();
    expect(packages?.textContent).toContain('9+');
    act(() => packages?.click());
    expect(mocks.execute).toHaveBeenCalledWith('tools.packageManager');

    mocks.wasm = true;
    await act(async () => root.render(<Sidebar />));
    expect(host.querySelector('[aria-label="diagnostics"]')).not.toBeNull();
    expect(host.querySelector('[aria-label="assistant"]')).toBeNull();
  });
});
//=============================================================================
