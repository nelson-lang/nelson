//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({
  applyNamedLayout: vi.fn(),
  buildCommandOnlyLayout: vi.fn(),
  buildDefaultLayout: vi.fn(),
  buildThreeColumnsLayout: vi.fn(),
  capabilities: { assistant: true, nflow: true, packageManager: true, packageUpdates: 2 },
  clearRecentFiles: vi.fn(),
  dock: { getPanel: vi.fn(() => undefined) },
  engineBusy: true,
  ensureCorePanel: vi.fn(),
  focusPanelById: vi.fn(),
  getRecentFiles: vi.fn(() => ['C:/work/demo.m']),
  getShellVisibility: vi.fn(() => ({ rail: true, status: true, toolbar: true })),
  isWasm: false,
  listNamedLayouts: vi.fn(() => ['Snapshot']),
  listOpenPanels: vi.fn(() => [{ id: 'custom', title: 'Custom panel' }]),
  openDesktopPicker: vi.fn(),
  openEditor: vi.fn(),
  openNotebook: vi.fn(),
  openShell: vi.fn(),
  requestTheme: vi.fn(),
  rpc: vi.fn(() => Promise.resolve({ opened: true })),
  runCommand: vi.fn(() => Promise.resolve(undefined)),
  saveNamedLayout: vi.fn(),
  setShellVisibility: vi.fn(),
  tilePanels: vi.fn(),
  toggleCorePanel: vi.fn(),
  webConfirm: vi.fn(() => Promise.resolve(true)),
  webPrompt: vi.fn(() => Promise.resolve("saved'name")),
}));
//=============================================================================
vi.mock('../../src/components/AboutHost', () => ({ OPEN_ABOUT_EVENT: 'open-about' }));
vi.mock('../../src/components/DesktopFilePickerHost', () => ({
  openDesktopPicker: mocks.openDesktopPicker,
}));
vi.mock('../../src/components/ImportDataHost', () => ({ OPEN_IMPORT_EVENT: 'open-import' }));
vi.mock('../../src/components/PreferencesHost', () => ({ OPEN_PREFS_EVENT: 'open-prefs' }));
vi.mock('../../src/components/PromptHost', () => ({
  webConfirm: mocks.webConfirm,
  webPrompt: mocks.webPrompt,
}));
vi.mock('../../src/components/SetPathHost', () => ({ OPEN_SETPATH_EVENT: 'open-setpath' }));
vi.mock('../../src/desktop/desktop', () => ({
  ensureCorePanel: mocks.ensureCorePanel,
  focusPanelById: mocks.focusPanelById,
  getDockApi: () => mocks.dock,
  listOpenPanels: mocks.listOpenPanels,
  openEditor: mocks.openEditor,
  openNotebook: mocks.openNotebook,
  openShell: mocks.openShell,
  tilePanels: mocks.tilePanels,
  toggleCorePanel: mocks.toggleCorePanel,
}));
vi.mock('../../src/desktop/engineSession', () => ({
  isEngineBusy: () => mocks.engineBusy,
  runCommand: mocks.runCommand,
}));
vi.mock('../../src/desktop/layout', () => ({
  applyNamedLayout: mocks.applyNamedLayout,
  buildCommandOnlyLayout: mocks.buildCommandOnlyLayout,
  buildDefaultLayout: mocks.buildDefaultLayout,
  buildThreeColumnsLayout: mocks.buildThreeColumnsLayout,
  listNamedLayouts: mocks.listNamedLayouts,
  removeNamedLayout: vi.fn(),
  saveNamedLayout: mocks.saveNamedLayout,
}));
vi.mock('../../src/desktop/platform', () => ({
  isWasmRuntime: () => mocks.isWasm,
  primaryShortcut: (key: string) => `Ctrl+${key}`,
}));
vi.mock('../../src/desktop/recentFiles', () => ({
  clearRecentFiles: mocks.clearRecentFiles,
  getRecentFiles: mocks.getRecentFiles,
}));
vi.mock('../../src/desktop/shellState', () => ({
  getShellVisibility: mocks.getShellVisibility,
  setShellVisibility: mocks.setShellVisibility,
}));
vi.mock('../../src/desktop/theme', () => ({
  getThemePref: () => 'dark',
  requestTheme: mocks.requestTheme,
}));
vi.mock('../../src/desktop/capabilities', () => ({
  getConfigUrls: () => ({
    issues: 'https://example.test/issues',
    modulesRegistry: 'https://example.test/modules',
    website: 'https://example.test',
  }),
  getDesktopCapabilities: () => mocks.capabilities,
  packageManagerTitle: (updates: number) => `Package Manager (${updates})`,
}));
vi.mock('../../src/desktop/panelTitles', () => ({ corePanelTitle: (id: string) => `Panel ${id}` }));
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, value: string) => text.replace('%1', value),
}));
import { desktopActions, executeDesktopAction } from '../../src/desktop/actions';
//=============================================================================
async function flush(): Promise<void> {
  await Promise.resolve();
  await Promise.resolve();
}
//=============================================================================
beforeEach(() => {
  mocks.engineBusy = true;
  mocks.isWasm = false;
  mocks.capabilities = { assistant: true, nflow: true, packageManager: true, packageUpdates: 2 };
  mocks.dock.getPanel.mockReturnValue(undefined);
  vi.spyOn(window, 'open').mockReturnValue(null);
});
afterEach(() => {
  vi.restoreAllMocks();
  vi.clearAllMocks();
});
//=============================================================================
describe('desktop action execution', () => {
  it('runs every available action and delegates each side effect to its desktop service', async () => {
    const actions = desktopActions();
    expect(actions).toEqual(
      expect.arrayContaining([
        expect.objectContaining({ id: 'window.nflow' }),
        expect.objectContaining({ id: 'tools.packageManager', title: 'Package Manager (2)' }),
        expect.objectContaining({ id: 'layout.named:Snapshot' }),
        expect.objectContaining({ id: 'window.panel:custom' }),
        expect.objectContaining({ id: 'recent:C:/work/demo.m' }),
      ])
    );

    for (const action of actions) action.run();
    await flush();

    expect(mocks.rpc).toHaveBeenCalledWith('fs.create', {
      path: 'untitled.m',
      kind: 'file',
      content: '%% Nelson script\n',
    });
    expect(mocks.rpc).toHaveBeenCalledWith('term.interrupt', { busy: true });
    expect(mocks.openDesktopPicker).toHaveBeenCalledWith('execute');
    expect(mocks.openDesktopPicker).toHaveBeenCalledWith('editor');
    expect(mocks.openDesktopPicker).toHaveBeenCalledWith('directory');
    expect(mocks.runCommand).toHaveBeenCalledWith("load('saved''name')");
    expect(mocks.runCommand).toHaveBeenCalledWith("save('saved''name')");
    expect(mocks.runCommand).toHaveBeenCalledWith('doc');
    expect(mocks.runCommand).toHaveBeenCalledWith('exit');
    expect(mocks.openEditor).toHaveBeenCalledWith('C:/work/demo.m');
    expect(mocks.ensureCorePanel).toHaveBeenCalledWith('packages');
    expect(mocks.openNotebook).toHaveBeenCalledOnce();
    expect(mocks.openShell).toHaveBeenCalledOnce();
    expect(mocks.tilePanels).toHaveBeenCalledOnce();
    expect(mocks.buildDefaultLayout).toHaveBeenCalledTimes(2);
    expect(mocks.buildThreeColumnsLayout).toHaveBeenCalledWith(mocks.dock);
    expect(mocks.buildCommandOnlyLayout).toHaveBeenCalledWith(mocks.dock);
    expect(mocks.saveNamedLayout).toHaveBeenCalledWith("saved'name", mocks.dock);
    expect(mocks.applyNamedLayout).toHaveBeenCalledWith('Snapshot', mocks.dock);
    expect(mocks.focusPanelById).toHaveBeenCalledWith('custom');
    expect(mocks.clearRecentFiles).toHaveBeenCalledOnce();
    expect(mocks.requestTheme).toHaveBeenCalledWith('dark');
    expect(mocks.rpc).toHaveBeenCalledWith('external.open', { url: 'https://example.test' });
    expect(mocks.rpc).toHaveBeenCalledWith('external.open', {
      url: 'https://example.test/modules',
    });
    expect(mocks.rpc).toHaveBeenCalledWith('external.open', {
      url: 'https://example.test/issues',
    });
    expect(window.open).not.toHaveBeenCalled();
  });

  it('includes the wasm-only diagnostics action and does not execute disabled actions', () => {
    mocks.isWasm = true;
    const diagnostic = desktopActions().find((action) => action.id === 'view.diagnostics');
    expect(diagnostic).toBeDefined();
    diagnostic?.run();

    mocks.engineBusy = false;
    executeDesktopAction('engine.stop');
    executeDesktopAction('missing');
    expect(mocks.toggleCorePanel).toHaveBeenCalledWith('diagnostics');
    expect(mocks.rpc).not.toHaveBeenCalledWith('term.interrupt', { busy: true });
  });

  it('falls back to the browser when an external URL cannot use the native bridge', async () => {
    mocks.rpc.mockRejectedValueOnce(new Error('native bridge unavailable'));
    const website = desktopActions().find((action) => action.id === 'help.website');
    website?.run();
    await flush();

    expect(window.open).toHaveBeenCalledWith('https://example.test', '_blank', 'noopener');
  });

  // Regression: a web server has no window to give to nflow(), which failed
  // silently. The click itself must open the page, or popup blockers stop it.
  it('opens the NFlow page of the server instead of asking for a window', () => {
    Object.assign(mocks.capabilities, { launchMode: 'server' });
    executeDesktopAction('window.nflow');

    expect(window.open).toHaveBeenCalledWith('nflow/nflow.html', 'nelson-nflow');
    expect(mocks.runCommand).not.toHaveBeenCalled();
  });

  it('asks Nelson for the NFlow window outside server mode', () => {
    Object.assign(mocks.capabilities, { launchMode: 'webview' });
    executeDesktopAction('window.nflow');

    expect(mocks.runCommand).toHaveBeenCalledWith('nflow()');
    expect(window.open).not.toHaveBeenCalled();
  });
});
//=============================================================================
