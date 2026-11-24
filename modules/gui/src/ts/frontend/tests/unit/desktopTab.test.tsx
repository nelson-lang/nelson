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
  openMenu: vi.fn(),
  closeMenu: vi.fn(),
  undockFigure: vi.fn(),
  togglePanelFloating: vi.fn(),
  closeDesktopPanel: vi.fn(),
  movePanel: vi.fn(),
  panelCanClose: vi.fn(() => true),
  collapsed: vi.fn(() => false),
  toggleCollapsed: vi.fn(),
}));
//=============================================================================
vi.mock('dockview-react', () => ({
  DockviewDefaultTab: ({
    onContextMenu,
    onDoubleClick,
    ...props
  }: {
    onContextMenu: (event: React.MouseEvent) => void;
    onDoubleClick: (event: React.MouseEvent) => void;
  }) => (
    <button
      data-testid="dock-tab"
      onContextMenu={onContextMenu}
      onDoubleClick={onDoubleClick}
      {...props}
    >
      tab
    </button>
  ),
}));
vi.mock('../../src/components/ContextMenu', () => ({
  ContextMenu: () => null,
  useContextMenu: () => ({ menu: null, openMenu: mocks.openMenu, closeMenu: mocks.closeMenu }),
}));
vi.mock('../../src/desktop/desktop', () => ({
  closeDesktopPanel: mocks.closeDesktopPanel,
  undockFigure: mocks.undockFigure,
}));
vi.mock('../../src/desktop/collapse', () => ({
  isGroupCollapsed: mocks.collapsed,
  toggleGroupCollapsed: mocks.toggleCollapsed,
}));
vi.mock('../../src/desktop/panelActions', () => ({
  movePanel: mocks.movePanel,
  panelCanClose: mocks.panelCanClose,
  togglePanelFloating: mocks.togglePanelFloating,
}));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, value: unknown) => text.replace('%1', String(value)),
}));
import { DesktopTab } from '../../src/panels/DesktopTab';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
const subscription = { dispose: vi.fn() };
function props(): Record<string, unknown> {
  const tab = document.createElement('div');
  tab.className = 'dv-tab';
  tab.innerHTML = '<span class="dv-default-tab" data-panel-id="fig:4"></span>';
  const tabs = document.createElement('div');
  tabs.className = 'dv-tabs-container';
  tabs.appendChild(tab);
  const groupElement = document.createElement('div');
  groupElement.className = 'dv-groupview';
  groupElement.appendChild(tabs);
  groupElement.appendChild(document.createElement('div')).className = 'dv-content-container';
  const other = { api: { id: 'console' } };
  const current = {
    api: {
      id: 'fig:4',
      title: 'Figure 5',
      isVisible: true,
      location: { type: 'grid' },
      group: { element: groupElement, panels: [other] },
      isMaximized: () => false,
      maximize: vi.fn(),
      exitMaximized: vi.fn(),
      setActive: vi.fn(),
      onDidVisibilityChange: () => subscription,
      onDidTitleChange: () => subscription,
    },
  };
  current.api.group.panels.push(current);
  return {
    api: current.api,
    containerApi: { getPanel: vi.fn((id: string) => (id === 'fig:4' ? current : other)) },
  };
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
describe('DesktopTab', () => {
  it('opens actions for a figure tab and delegates selected menu commands', async () => {
    const panelProps = props();
    await act(async () => root.render(<DesktopTab {...(panelProps as never)} />));

    const tab = host.querySelector('[data-testid="dock-tab"]')!;
    act(() =>
      tab.dispatchEvent(new MouseEvent('contextmenu', { bubbles: true, cancelable: true }))
    );
    const items = mocks.openMenu.mock.calls[0]![1] as Array<{
      label?: string;
      onClick?: () => void;
    }>;
    expect(items.map((item) => item.label)).toContain('Undock (separate window)');
    items.find((item) => item.label === 'Undock (separate window)')?.onClick?.();
    items.find((item) => item.label === 'Move Left')?.onClick?.();
    expect(mocks.undockFigure).toHaveBeenCalledWith(4, 'Figure 5');
    expect(mocks.movePanel).toHaveBeenCalledWith(expect.anything(), expect.anything(), 'left');

    act(() => tab.dispatchEvent(new MouseEvent('dblclick', { bubbles: true, cancelable: true })));
    expect(mocks.togglePanelFloating).toHaveBeenCalledWith(expect.anything(), expect.anything());
  });
});
//=============================================================================
