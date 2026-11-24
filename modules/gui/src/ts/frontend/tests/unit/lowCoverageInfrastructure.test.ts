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
  loaderConfig: vi.fn(),
  registerLanguage: vi.fn(),
  rpc: vi.fn(),
  setMonarchTokensProvider: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
vi.mock('@monaco-editor/react', () => ({ loader: { config: mocks.loaderConfig } }));
vi.mock('monaco-editor/editor/editor.api', () => ({
  languages: {
    register: mocks.registerLanguage,
    setMonarchTokensProvider: mocks.setMonarchTokensProvider,
  },
}));
vi.mock('monaco-editor/editor/editor.main', () => ({}));
vi.mock('monaco-editor/editor/editor.worker?worker&inline', () => ({
  default: class EditorWorker {},
}));
//=============================================================================
beforeEach(() => {
  localStorage.clear();
  mocks.loaderConfig.mockReset();
  mocks.registerLanguage.mockReset();
  mocks.rpc.mockReset();
  mocks.setMonarchTokensProvider.mockReset();
  vi.resetModules();
  vi.useFakeTimers();
  vi.setSystemTime(new Date('2026-12-16T12:00:00Z'));
});
afterEach(() => {
  vi.useRealTimers();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});
//=============================================================================
describe('low coverage infrastructure', () => {
  it('keeps detached figures alive and reopens only stale popup registrations', async () => {
    const detached = await import('../../src/desktop/figureDetach');
    detached.markDetached(3, 'Surface');
    expect(detached.isDetached(3)).toBe(true);
    expect(detached.isDetached(4)).toBe(false);

    const stopBeat = detached.startDetachedHeartbeat(3);
    vi.setSystemTime(new Date('2026-12-16T12:00:01Z'));
    vi.advanceTimersByTime(1000);
    expect(
      JSON.parse(localStorage.getItem('nelson-webview.detachedFigures') ?? '{}')['3'].beat
    ).toBe(Date.now());
    stopBeat();

    detached.markDetached(4, 'Stale');
    vi.setSystemTime(new Date('2026-12-16T12:00:06Z'));
    const reopen = vi.fn();
    const stopWatch = detached.startDetachedWatcher(reopen);
    vi.advanceTimersByTime(1000);
    expect(reopen).toHaveBeenCalledWith(3, 'Surface');
    expect(reopen).toHaveBeenCalledWith(4, 'Stale');
    expect(detached.isDetached(3)).toBe(false);
    detached.clearDetached(99);
    detached.clearDetached(4);
    stopWatch();
  });

  it('normalizes notebook RPC results, retries the live-figure cleanup and handles transport failure', async () => {
    const kernel = await import('../../src/notebook/kernel');
    mocks.rpc
      .mockResolvedValueOnce({ errorMessage: 'temporary failure' })
      .mockResolvedValueOnce({ ok: true, output: 'done', figures: [{ handle: 1 }] })
      .mockResolvedValueOnce({ ok: true })
      .mockResolvedValueOnce({ ok: true });

    await expect(kernel.runCell('first')).resolves.toMatchObject({
      ok: false,
      errorMessage: 'temporary failure',
      figures: [],
    });
    await expect(kernel.runCell('second', [7])).resolves.toMatchObject({
      ok: true,
      output: 'done',
      figures: [{ handle: 1 }],
    });
    expect(mocks.rpc).toHaveBeenNthCalledWith(1, 'notebook.run', {
      code: 'first',
      interactiveFigures: true,
      reuseHandles: [],
      resetLiveFigures: true,
    });
    expect(mocks.rpc).toHaveBeenNthCalledWith(2, 'notebook.run', {
      code: 'second',
      interactiveFigures: true,
      reuseHandles: [7],
      resetLiveFigures: true,
    });
    await expect(kernel.applyWorkspace(['x = 1', '', 'y = 2;'])).resolves.toMatchObject({
      ok: true,
    });
    expect(mocks.rpc).toHaveBeenLastCalledWith('notebook.run', {
      code: 'x = 1;\ny = 2;',
      interactiveFigures: true,
      reuseHandles: [],
      resetLiveFigures: false,
    });
    await expect(kernel.applyWorkspace([' ', ''])).resolves.toBeUndefined();
    await expect(kernel.resetWorkspace()).resolves.toMatchObject({ ok: true });

    mocks.rpc.mockRejectedValueOnce(new Error('offline'));
    await expect(kernel.runCell('third')).resolves.toMatchObject({
      ok: false,
      errorId: 'Nelson:Notebook:transport',
      errorMessage: 'offline',
    });
  });

  it('configures the self-hosted Monaco worker and language exactly once', async () => {
    const { setupMonaco } = await import('../../src/editor/monacoSetup');
    setupMonaco();
    setupMonaco();

    expect(mocks.loaderConfig).toHaveBeenCalledOnce();
    expect(mocks.registerLanguage).toHaveBeenCalledWith({ id: 'nelson' });
    expect(mocks.setMonarchTokensProvider).toHaveBeenCalledOnce();
    const environment = (self as unknown as { MonacoEnvironment?: { getWorker: () => unknown } })
      .MonacoEnvironment;
    expect(environment?.getWorker()).toBeInstanceOf(Object);
  });

  it('persists, resolves and broadcasts themes for both system schemes', async () => {
    const matchMedia = vi.fn().mockReturnValue({ matches: true });
    vi.stubGlobal('matchMedia', matchMedia);
    const theme = await import('../../src/desktop/theme');
    const events: string[] = [];
    window.addEventListener(theme.THEME_CHANGE_EVENT, (event) => {
      events.push((event as CustomEvent<string>).detail);
    });
    const listener = vi.fn();
    const unsubscribe = theme.subscribeScheme(listener);

    expect(theme.resolveScheme('system')).toBe('dark');
    matchMedia.mockReturnValue({ matches: false });
    expect(theme.resolveScheme('system')).toBe('light');
    expect(theme.resolveScheme('light')).toBe('light');
    expect(theme.dockviewThemeClass('dark')).toBe('dockview-theme-abyss');
    expect(theme.dockviewThemeClass('light')).toBe('dockview-theme-light');
    expect(theme.xtermTheme('dark').background).toBe('#1e1e1e');
    expect(theme.xtermTheme('light').background).toBe('#ffffff');

    theme.setThemePref('dark');
    expect(theme.getThemePref()).toBe('dark');
    theme.requestTheme('light');
    expect(events).toEqual(['light']);
    theme.setActiveScheme('light');
    theme.setActiveScheme('dark');
    theme.setActiveScheme('dark');
    expect(theme.getActiveScheme()).toBe('dark');
    expect(listener).toHaveBeenCalledTimes(2);
    expect(listener).toHaveBeenLastCalledWith('dark');
    unsubscribe();
  });
});
//=============================================================================
