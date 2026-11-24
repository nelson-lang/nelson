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
import { afterAll, afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const canvas = vi.hoisted(() => {
  const getContext = HTMLCanvasElement.prototype.getContext;
  HTMLCanvasElement.prototype.getContext = () => null;
  return { getContext };
});
//=============================================================================
const mocks = vi.hoisted(() => ({
  rpc: vi.fn(),
  reportFigureRendererInfo: vi.fn(),
}));
//=============================================================================
vi.mock('dockview-react', () => ({ DockviewReact: () => <div data-testid="dockview" /> }));
vi.mock('../../src/panels/FigurePanel', () => ({
  FigurePanel: ({ handle, title }: { handle: number; title: string }) => (
    <div data-testid="figure-panel">
      {handle}:{title}
    </div>
  ),
}));
vi.mock('../../src/components/PromptHost', () => ({
  PromptHost: () => <div data-testid="prompt" />,
}));
vi.mock('../../src/components/AudioUnlockHost', () => ({
  AudioUnlockHost: () => <div data-testid="audio" />,
}));
vi.mock('../../src/rpc/client', () => ({
  isBackendConnected: () => true,
  onPush: () => () => undefined,
  rpc: mocks.rpc,
}));
vi.mock('../../src/desktop/engineSession', () => ({
  isEngineBusy: () => false,
  onEngineReady: () => () => undefined,
  runCommand: vi.fn(),
}));
vi.mock('../../src/desktop/externalMessages', () => ({
  installNelsonDesktopMessageBridge: () => () => undefined,
}));
vi.mock('../../src/desktop/editorInsertRouter', () => ({ installEditorInsertRouter: vi.fn() }));
vi.mock('../../src/desktop/showPanelRouter', () => ({ installShowPanelRouter: vi.fn() }));
vi.mock('../../src/panels/figureRendererInfo', () => ({
  reportFigureRendererInfo: mocks.reportFigureRendererInfo,
}));
vi.mock('../../src/desktop/currentDirectory', () => ({
  refreshCurrentDirectory: vi.fn(() => Promise.resolve()),
}));
vi.mock('../../src/desktop/capabilities', () => ({
  getDesktopCapabilities: () => ({ launchMode: 'webview' }),
  refreshDesktopCapabilities: vi.fn(() => Promise.resolve(true)),
  setClientRole: vi.fn(),
  setLaunchMode: vi.fn(),
  setPackageUpdates: vi.fn(),
}));
vi.mock('../../src/desktop/statusMessage', () => ({ showStatusMessage: vi.fn() }));
vi.mock('../../src/desktop/shellState', () => ({
  useShellVisibility: () => ({ toolbar: true, rail: true, status: true }),
}));
vi.mock('../../src/desktop/theme', () => ({
  THEME_CHANGE_EVENT: 'nelson-webview.theme-change',
  dockviewThemeClass: () => 'dockview-theme',
  getThemePref: () => 'light',
  resolveScheme: () => 'light',
  setActiveScheme: vi.fn(),
  setThemePref: vi.fn(),
}));
vi.mock('../../src/desktop/platform', () => ({ hasPrimaryModifier: () => false }));
vi.mock('../../src/desktop/desktop', () => ({
  ensureCorePanel: vi.fn(),
  getDockApi: () => null,
  setDockApi: vi.fn(),
  watchDebuggerStops: vi.fn(),
}));
import { App } from '../../src/App';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  for (let i = 0; i < 6; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockReturnValue(null);
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'figure.list')
      return Promise.resolve({ figures: [{ handle: 7, title: 'Surface' }] });
    if (method === 'figure.getDisplayList') {
      return Promise.resolve({
        width: 640,
        height: 480,
        primitives: [{ kind: 'line' }, { kind: 'line' }],
      });
    }
    if (method === 'app.heartbeat') return new Promise(() => undefined);
    return Promise.resolve({});
  });
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
//=============================================================================
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  history.replaceState(null, '', '/');
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
  vi.clearAllMocks();
});
//=============================================================================
afterAll(() => {
  HTMLCanvasElement.prototype.getContext = canvas.getContext;
});
//=============================================================================
describe('App entry routes', () => {
  it('renders a standalone figure window using the resolved title', async () => {
    history.replaceState(null, '', '/?figure=7');
    await act(async () => root.render(<App />));
    await flush();

    expect(host.querySelector('[data-testid="figure-panel"]')?.textContent).toBe('7:Surface');
    expect(host.querySelector('[data-testid="prompt"]')).toBeTruthy();
    expect(host.querySelector('[data-testid="audio"]')).toBeTruthy();
  });

  it('runs the render-all probe and summarizes every display list', async () => {
    history.replaceState(null, '', '/?renderall=1');
    await act(async () => root.render(<App />));
    await flush();

    expect(host.textContent).toContain('OK 7 640x480 line=2');
    expect(host.querySelector('#renderall')?.getAttribute('data-done')).toBe('1');
    expect(mocks.rpc).toHaveBeenCalledWith('figure.getDisplayList', { handle: 7 });
  });
});
//=============================================================================
