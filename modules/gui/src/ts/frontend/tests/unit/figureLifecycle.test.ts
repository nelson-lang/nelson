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
  clearDetached: vi.fn(),
  closeFigurePanel: vi.fn(),
  dockFigureFromWindow: vi.fn(),
  getDesktopCapabilities: vi.fn(() => ({ launchMode: 'browser' })),
  getDockActivationSerial: vi.fn(() => 4),
  handleClipboardImage: vi.fn(),
  installWebToolPushes: vi.fn(() => () => undefined),
  isDetached: vi.fn(() => false),
  isEngineBusy: vi.fn(() => false),
  isFigureInWindow: vi.fn(() => false),
  isFigureLive: vi.fn(() => false),
  isWasmRuntime: vi.fn(() => false),
  markFigureInWindow: vi.fn(),
  onEngineReady: vi.fn(() => () => undefined),
  onPush: vi.fn(),
  openEditor: vi.fn(),
  openFigure: vi.fn(),
  openFigureInSeparateWindow: vi.fn(),
  openHelp: vi.fn(),
  openNotebook: vi.fn(),
  openShell: vi.fn(),
  rpc: vi.fn(),
  startDetachedWatcher: vi.fn(() => () => undefined),
  subscribeEngine: vi.fn(() => () => undefined),
  tf: vi.fn((template: string, value: number) => template.replace('%1', String(value))),
  unmarkFigureInWindow: vi.fn(),
  updateFigurePanelTitle: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/desktop/desktop', () => ({
  FIGURE_CLOSED_EVENT: 'nelson-webview.figure-closed',
  closeFigurePanel: mocks.closeFigurePanel,
  dockFigureFromWindow: mocks.dockFigureFromWindow,
  getDockActivationSerial: mocks.getDockActivationSerial,
  isFigureInWindow: mocks.isFigureInWindow,
  markFigureInWindow: mocks.markFigureInWindow,
  openEditor: mocks.openEditor,
  openFigure: mocks.openFigure,
  openFigureInSeparateWindow: mocks.openFigureInSeparateWindow,
  openHelp: mocks.openHelp,
  openNotebook: mocks.openNotebook,
  openShell: mocks.openShell,
  unmarkFigureInWindow: mocks.unmarkFigureInWindow,
  updateFigurePanelTitle: mocks.updateFigurePanelTitle,
}));
vi.mock('../../src/rpc/client', () => ({ onPush: mocks.onPush, rpc: mocks.rpc }));
vi.mock('../../src/desktop/webTools', () => ({ installWebToolPushes: mocks.installWebToolPushes }));
vi.mock('../../src/desktop/figureDetach', () => ({
  clearDetached: mocks.clearDetached,
  isDetached: mocks.isDetached,
  startDetachedWatcher: mocks.startDetachedWatcher,
}));
vi.mock('../../src/desktop/clipboardImage', () => ({
  handleClipboardImage: mocks.handleClipboardImage,
}));
vi.mock('../../src/desktop/capabilities', () => ({
  getDesktopCapabilities: mocks.getDesktopCapabilities,
}));
vi.mock('../../src/desktop/engineSession', () => ({
  isEngineBusy: mocks.isEngineBusy,
  onEngineReady: mocks.onEngineReady,
  subscribeEngine: mocks.subscribeEngine,
}));
vi.mock('../../src/desktop/platform', () => ({ isWasmRuntime: mocks.isWasmRuntime }));
vi.mock('../../src/notebook/liveFigures', () => ({ isFigureLive: mocks.isFigureLive }));
vi.mock('../../src/i18n', () => ({ tf: mocks.tf }));
import { installFigureLifecycle } from '../../src/desktop/figureLifecycle';
//=============================================================================
type Handler = (payload: unknown) => void;
const handlers = new Map<string, Handler>();
beforeEach(() => {
  vi.useFakeTimers();
  handlers.clear();
  mocks.onPush.mockImplementation((channel: string, handler: Handler) => {
    handlers.set(channel, handler);
    return () => handlers.delete(channel);
  });
  mocks.rpc.mockResolvedValue({ figures: [] });
});
//=============================================================================
afterEach(() => {
  vi.useRealTimers();
  vi.clearAllMocks();
});
//=============================================================================
describe('figure lifecycle', () => {
  it('routes lifecycle pushes to the matching desktop surfaces', async () => {
    const dispose = installFigureLifecycle({ panels: [] } as never);
    await vi.runOnlyPendingTimersAsync();

    handlers.get('figure.created')?.({ handle: 2, title: 'Surface' });
    await vi.runOnlyPendingTimersAsync();
    expect(mocks.openFigure).toHaveBeenCalledWith(2, 'Surface', { focus: true });

    handlers.get('figure.title')?.({ handle: 2, title: 'Updated' });
    expect(mocks.updateFigurePanelTitle).toHaveBeenCalledWith(2, 'Updated');

    handlers.get('figure.window')?.({ handle: 2, open: true });
    expect(mocks.markFigureInWindow).toHaveBeenCalledWith(2);
    expect(mocks.closeFigurePanel).toHaveBeenCalledWith(2);
    handlers.get('figure.window')?.({ handle: 2, open: false, reason: 'close' });
    expect(mocks.rpc).toHaveBeenCalledWith('figure.close', { handle: 2 });

    handlers.get('figure.closed')?.({ handle: 2 });
    expect(mocks.clearDetached).toHaveBeenCalledWith(2);
    expect(mocks.unmarkFigureInWindow).toHaveBeenCalledWith(2);
    dispose();
  });

  it('opens native windows for webview figures and routes auxiliary pushes', async () => {
    mocks.getDesktopCapabilities.mockReturnValue({ launchMode: 'webview' });
    const dispose = installFigureLifecycle({ panels: [] } as never);
    await vi.runOnlyPendingTimersAsync();

    handlers.get('figure.created')?.({ handle: 5, title: 'Native', windowStyle: 'normal' });
    await vi.runOnlyPendingTimersAsync();
    expect(mocks.openFigureInSeparateWindow).toHaveBeenCalledWith(5, 'Native');

    handlers.get('terminal.open')?.({});
    handlers.get('help.show')?.({ open: 'graphics/plot.html' });
    handlers.get('editor.show')?.({ path: '/tmp/demo.m', line: 8, column: 3 });
    handlers.get('notebook.open')?.({ path: '/tmp/live.nlx' });
    handlers.get('clipboard.image')?.({ dataUrl: 'data:image/png;base64,AA==' });
    await Promise.resolve();
    expect(mocks.openShell).toHaveBeenCalledOnce();
    expect(mocks.openHelp).toHaveBeenCalledWith(undefined, {
      open: 'graphics/plot.html',
      search: undefined,
    });
    expect(mocks.openEditor).toHaveBeenCalledWith('/tmp/demo.m', 8, 3);
    expect(mocks.openNotebook).toHaveBeenCalledWith('/tmp/live.nlx');
    expect(mocks.handleClipboardImage).toHaveBeenCalledWith('data:image/png;base64,AA==');
    dispose();
  });
});
//=============================================================================
