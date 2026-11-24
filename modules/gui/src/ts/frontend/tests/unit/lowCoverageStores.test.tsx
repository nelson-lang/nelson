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
  htmlPushes: new Map<string, (payload: unknown) => void>(),
  rpc: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({
  onPush: (channel: string, callback: (payload: unknown) => void) => {
    mocks.htmlPushes.set(channel, callback);
    return () => mocks.htmlPushes.delete(channel);
  },
  rpc: mocks.rpc,
}));
//=============================================================================
const mounted: Array<{ root: Root; host: HTMLDivElement }> = [];
function mount(element: JSX.Element): HTMLDivElement {
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  mounted.push({ root, host });
  act(() => root.render(element));
  return host;
}
//=============================================================================
beforeEach(() => {
  localStorage.clear();
  mocks.htmlPushes.clear();
  mocks.rpc.mockReset();
  vi.resetModules();
});
afterEach(() => {
  for (const { root, host } of mounted.splice(0)) {
    act(() => root.unmount());
    host.remove();
  }
  vi.useRealTimers();
  vi.restoreAllMocks();
});
//=============================================================================
describe('low coverage desktop stores', () => {
  it('publishes and expires the transient status message through its hook', async () => {
    vi.useFakeTimers();
    const status = await import('../../src/desktop/statusMessage');
    const host = mount(<StatusProbe useStatusMessage={status.useStatusMessage} />);
    expect(host.textContent).toBe('');

    act(() => status.showStatusMessage('Saved', 10));
    expect(host.textContent).toBe('Saved');
    act(() => vi.advanceTimersByTime(10));
    expect(host.textContent).toBe('');
  });

  it('opens, deduplicates and closes variable editor tabs through its hook', async () => {
    const variables = await import('../../src/desktop/variableHost');
    const host = mount(<VariableProbe useVariableHost={variables.useVariableHost} />);
    expect(host.textContent).toBe('|');

    act(() => variables.selectVariable('A'));
    act(() => variables.selectVariable('B'));
    act(() => variables.selectVariable('A'));
    expect(host.textContent).toBe('A,B|A');
    act(() => variables.closeVariable('B'));
    expect(host.textContent).toBe('A|A');
    act(() => variables.closeVariable('A'));
    expect(host.textContent).toBe('|');
    act(() => variables.selectVariable(''));
    expect(host.textContent).toBe('|');
  });

  it('normalizes and shares directory changes while coalescing refreshes', async () => {
    const directory = await import('../../src/desktop/currentDirectory');
    expect(
      directory.normalizeCurrentDirectory({
        cwd: undefined,
        separator: '',
        recentDirectories: [
          'a',
          '',
          1 as unknown as string,
          'b',
          'c',
          'd',
          'e',
          'f',
          'g',
          'h',
          'i',
        ],
      })
    ).toEqual({
      cwd: '',
      separator: '/',
      recentDirectories: ['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i'],
    });
    let resolveRefresh: ((value: unknown) => void) | undefined;
    mocks.rpc.mockImplementation(
      () =>
        new Promise((resolve) => {
          resolveRefresh = resolve;
        })
    );
    const listener = vi.fn();
    const unsubscribe = directory.subscribeCurrentDirectory(listener);
    const first = directory.refreshCurrentDirectory();
    const second = directory.refreshCurrentDirectory();
    expect(first).toBe(second);
    expect(mocks.rpc).toHaveBeenCalledOnce();
    resolveRefresh?.({ cwd: 'C:\\work', separator: '\\', recentDirectories: ['C:\\work'] });
    await expect(first).resolves.toMatchObject({ cwd: 'C:\\work', separator: '\\' });
    expect(listener).toHaveBeenCalledOnce();
    mocks.rpc.mockResolvedValueOnce({ cwd: '/tmp', separator: '/', recentDirectories: [] });
    await expect(directory.changeCurrentDirectory('/tmp')).resolves.toEqual({
      cwd: '/tmp',
      separator: '/',
      recentDirectories: [],
    });
    unsubscribe();
  });

  it('retitles only stale core dock panels and resolves unknown titles verbatim', async () => {
    const titles = await import('../../src/desktop/panelTitles');
    expect(titles.corePanelTitle('console')).toBe('Command Window');
    expect(titles.corePanelTitle('third-party')).toBe('third-party');
    const setConsole = vi.fn();
    const setCurrent = vi.fn();
    titles.retitleCorePanels({
      panels: [
        { id: 'console', title: 'Old title', api: { setTitle: setConsole } },
        { id: 'files', title: 'Files', api: { setTitle: setCurrent } },
        { id: 'foreign', title: 'Foreign', api: { setTitle: vi.fn() } },
      ],
    } as never);
    expect(setConsole).toHaveBeenCalledWith('Command Window');
    expect(setCurrent).not.toHaveBeenCalled();
  });

  it('trims only a matching transcript suffix and keeps the original immutable', async () => {
    const trim = await import('../../src/console/lineTrim');
    const lines = [
      [
        { text: 'answer: ', style: {} },
        { text: '>> ', style: { color: 'red' } },
      ],
    ];
    expect(trim.removeTrailingTextFromLine(lines[0], '')).toBeNull();
    expect(trim.removeTrailingTextFromLine(lines[0], 'missing')).toBeNull();
    expect(trim.removeTrailingTextFromLine(lines[0], '>> ')).toEqual([
      { text: 'answer: ', style: {} },
    ]);
    expect(trim.linesWithoutTrailingText(lines, '>> ')).toEqual([
      [{ text: 'answer: ', style: {} }],
    ]);
    expect(lines[0][1].text).toBe('>> ');
    expect(trim.linesWithoutTrailingText([], '>> ')).toEqual([]);
  });

  it('buffers valid HTML pushes, notifies subscribers and ignores malformed pushes', async () => {
    const html = await import('../../src/desktop/htmlStore');
    const notify = vi.fn();
    const unsubscribe = html.subscribeHtml(notify);
    mocks.htmlPushes.get('html.show')?.({ html: 42 });
    expect(html.getHtmlBlocks()).toEqual([]);
    mocks.htmlPushes.get('html.show')?.({ html: '<b>first</b>' });
    expect(html.getHtmlBlocks()).toEqual(['<b>first</b>']);
    expect(notify).toHaveBeenCalledOnce();
    unsubscribe();
    mocks.htmlPushes.get('html.show')?.({ html: '<i>second</i>' });
    expect(notify).toHaveBeenCalledOnce();
    expect(html.getHtmlBlocks()).toEqual(['<b>first</b>', '<i>second</i>']);
  });

  it('handles platform paths and persists shell visibility changes without duplicate notifications', async () => {
    const paths = await import('../../src/desktop/paths');
    expect(paths.baseName('C:\\work/file.m')).toBe('file.m');
    expect(paths.baseName('plain')).toBe('plain');
    expect(paths.dirName('/work/file.m')).toBe('/work');
    expect(paths.dirName('C:\\work\\file.m')).toBe('C:\\work');
    expect(paths.dirName('plain')).toBe('');

    const shell = await import('../../src/desktop/shellState');
    const notify = vi.fn();
    const unsubscribe = shell.subscribeShellVisibility(notify);
    expect(shell.getShellVisibility()).toEqual({ toolbar: true, rail: true, status: true });
    shell.setShellVisibility('toolbar', false);
    shell.setShellVisibility('toolbar', false);
    expect(shell.getShellVisibility()).toEqual({ toolbar: false, rail: true, status: true });
    expect(notify).toHaveBeenCalledOnce();
    unsubscribe();
  });
});
//=============================================================================
function StatusProbe({ useStatusMessage }: { useStatusMessage: () => string }): JSX.Element {
  return <output>{useStatusMessage()}</output>;
}
function VariableProbe({
  useVariableHost,
}: {
  useVariableHost: () => { names: string[]; active: string };
}): JSX.Element {
  const state = useVariableHost();
  return <output>{`${state.names.join(',')}|${state.active}`}</output>;
}
//=============================================================================
