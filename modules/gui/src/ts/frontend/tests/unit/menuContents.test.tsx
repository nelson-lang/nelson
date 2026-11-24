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
  clearRecent: vi.fn(),
  removeLayout: vi.fn(),
  capabilities: { packageManager: true, packageUpdates: 2 },
}));
//=============================================================================
vi.mock('../../src/desktop/recentFiles', () => ({ clearRecentFiles: mocks.clearRecent }));
vi.mock('../../src/desktop/layout', () => ({ removeNamedLayout: mocks.removeLayout }));
vi.mock('../../src/components/DesktopIcon', () => ({ DesktopIcon: () => <span /> }));
vi.mock('../../src/desktop/capabilities', () => ({
  getDesktopCapabilities: () => mocks.capabilities,
  packageManagerTitle: (updates: number) => `Packages (${updates})`,
  subscribeDesktopCapabilities: () => () => undefined,
}));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, value: unknown) => text.replace('%1', String(value)),
}));
import {
  EditMenu,
  FileMenu,
  HelpMenu,
  ViewMenu,
  WindowMenu,
} from '../../src/components/MenuContents';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
let run: ReturnType<typeof vi.fn>;
let close: ReturnType<typeof vi.fn>;
function click(label: string): void {
  const button = Array.from(host.querySelectorAll('button')).find(
    (item) => item.textContent?.trim() === label
  );
  expect(button).toBeTruthy();
  act(() => button!.dispatchEvent(new MouseEvent('click', { bubbles: true })));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  run = vi.fn();
  close = vi.fn();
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
describe('desktop menu contents', () => {
  it('runs file and help commands and clears recent files', async () => {
    await act(async () =>
      root.render(<FileMenu close={close} recent={['C:/work/demo.m']} run={run} />)
    );
    click('New Script');
    click('demo.m');
    click('Clear recent files');
    expect(run).toHaveBeenCalledWith('file.newScript');
    expect(run).toHaveBeenCalledWith('recent:C:/work/demo.m');
    expect(mocks.clearRecent).toHaveBeenCalledOnce();
    expect(close).toHaveBeenCalledOnce();

    await act(async () => root.render(<HelpMenu run={run} />));
    click('About Nelson');
    expect(run).toHaveBeenCalledWith('help.about');
  });

  it('runs view and window commands and removes a saved layout', async () => {
    const actions = [{ id: 'view.toolbar', title: 'Toolbar', category: 'View', checked: true }];
    await act(async () =>
      root.render(
        <ViewMenu
          close={close}
          layoutActions={[{ id: 'layout.reset', title: 'Reset layout', category: 'Layout' }]}
          namedLayouts={['compact']}
          run={run}
          themeActions={[{ id: 'theme.dark', title: 'Dark', category: 'Theme', checked: true }]}
          viewActions={actions}
        />
      )
    );
    click('Toolbar');
    click('Dark');
    click('Reset layout');
    click('compact');
    const remove = host.querySelector('[aria-label="Remove layout compact"]')!;
    act(() => remove.dispatchEvent(new MouseEvent('click', { bubbles: true })));
    expect(run).toHaveBeenCalledWith('view.toolbar');
    expect(run).toHaveBeenCalledWith('layout.named:compact');
    expect(mocks.removeLayout).toHaveBeenCalledWith('compact');

    await act(async () =>
      root.render(
        <WindowMenu nflowAvailable openPanels={[{ id: 'console', title: 'Console' }]} run={run} />
      )
    );
    click('NFlow');
    click('Terminal');
    click('Text Editor');
    click('Tile panels');
    click('Packages (2)');
    click('Console');
    expect(run).toHaveBeenCalledWith('window.nflow');
    expect(run).toHaveBeenCalledWith('tools.packageManager');
    expect(run).toHaveBeenCalledWith('window.panel:console');
  });

  it('routes every remaining edit, file and help menu command', async () => {
    await act(async () => root.render(<EditMenu run={run} />));
    click('Select All');
    click('Clear Command Window');
    click('Clear Workspace');
    click('&Preferences...');

    await act(async () => root.render(<FileMenu close={close} recent={[]} run={run} />));
    for (const label of [
      'New Notebook',
      'New Function',
      '&New Figure',
      '&Execute...',
      'Open in Editor…',
      'Import Data…',
      'Change current directory…',
      'Display current directory',
      'Set Path…',
      '&Load Workspace...',
      '&Save Workspace...',
      'E&xit',
    ]) {
      click(label);
    }

    await act(async () => root.render(<HelpMenu run={run} />));
    for (const label of [
      'Documentation',
      '&Examples',
      'Check for updates',
      'Nelson website',
      'Modules Registry',
      'Bugs and Requests',
    ]) {
      click(label);
    }
    expect(run).toHaveBeenCalledWith('edit.preferences');
    expect(run).toHaveBeenCalledWith('file.saveWorkspace');
    expect(run).toHaveBeenCalledWith('help.modulesRegistry');
    expect(run).toHaveBeenCalledWith('help.issues');
  });
});
//=============================================================================
