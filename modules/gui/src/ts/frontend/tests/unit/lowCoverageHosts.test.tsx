//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act, type ReactNode } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({
  defaultPrefs: {
    consoleFontSize: 14,
    consoleFontFamily: 'Consolas, monospace',
    consoleWrap: true,
    editorFontSize: 13,
    editorTabSize: 4,
  },
  getPrefs: vi.fn(),
  onEngineReady: vi.fn(),
  onReady: undefined as undefined | ((prompt: unknown) => void),
  openNotebook: vi.fn(),
  requestTheme: vi.fn(),
  resetInterfacePreferences: vi.fn(),
  rpc: vi.fn(),
  runCommand: vi.fn(),
  sendNotebookCommand: vi.fn(),
  setPrefs: vi.fn(),
  setShellVisibility: vi.fn(),
  showStatusMessage: vi.fn(),
  webPrompt: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
vi.mock('../../src/desktop/desktop', () => ({ openNotebook: mocks.openNotebook }));
vi.mock('../../src/notebook/commands', () => ({ sendNotebookCommand: mocks.sendNotebookCommand }));
vi.mock('../../src/desktop/engineSession', () => ({
  onEngineReady: (listener: (prompt: unknown) => void) => {
    mocks.onReady = listener;
    return () => {
      mocks.onReady = undefined;
    };
  },
  runCommand: mocks.runCommand,
}));
vi.mock('../../src/components/PromptHost', () => ({ webPrompt: mocks.webPrompt }));
vi.mock('../../src/desktop/prefs', () => ({
  DEFAULT_PREFS: mocks.defaultPrefs,
  getPrefs: mocks.getPrefs,
  setPrefs: mocks.setPrefs,
}));
vi.mock('../../src/desktop/persistentStorage', () => ({
  resetInterfacePreferences: mocks.resetInterfacePreferences,
}));
vi.mock('../../src/desktop/theme', () => ({ requestTheme: mocks.requestTheme }));
vi.mock('../../src/desktop/shellState', () => ({
  setShellVisibility: mocks.setShellVisibility,
}));
vi.mock('../../src/desktop/statusMessage', () => ({ showStatusMessage: mocks.showStatusMessage }));
vi.mock('../../src/desktop/capabilities', () => ({
  getConfigUrls: () => ({ website: 'https://nelson.example/' }),
}));
vi.mock('../../src/components/DesktopIcon', () => ({ DesktopIcon: () => <span /> }));
vi.mock('../../src/components/MenuBar', () => ({
  MenuItem: ({
    children,
    label,
    name,
    open,
    setOpen,
  }: {
    children: ReactNode;
    label: string;
    name: string;
    open: string | null;
    setOpen: (name: string | null) => void;
  }) => (
    <div className="menubar__item" data-menu={name}>
      <button onClick={() => setOpen(open === name ? null : name)}>{label}</button>
      {open === name ? children : null}
    </div>
  ),
}));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, value: unknown) => text.replace('%1', String(value)),
}));
import { AboutHost, OPEN_ABOUT_EVENT } from '../../src/components/AboutHost';
import { NotebookMenuBar } from '../../src/components/NotebookMenuBar';
import { OPEN_PLOTS_EVENT, PlotGalleryHost } from '../../src/components/PlotGalleryHost';
import { OPEN_PREFS_EVENT, PreferencesHost } from '../../src/components/PreferencesHost';
import { OPEN_SETPATH_EVENT, SetPathHost } from '../../src/components/SetPathHost';
//=============================================================================
let host: HTMLDivElement;
let root: Root;
async function flush(): Promise<void> {
  for (let i = 0; i < 6; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function button(label: string): HTMLButtonElement {
  return Array.from(host.querySelectorAll('button')).find((item) => item.textContent === label)!;
}
function change(input: HTMLInputElement | HTMLSelectElement, value: string): void {
  const prototype =
    input instanceof HTMLInputElement ? HTMLInputElement.prototype : HTMLSelectElement.prototype;
  Object.getOwnPropertyDescriptor(prototype, 'value')?.set?.call(input, value);
  act(() => input.dispatchEvent(new Event('change', { bubbles: true })));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.getPrefs.mockReturnValue({ ...mocks.defaultPrefs });
  mocks.resetInterfacePreferences.mockResolvedValue(undefined);
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'ping') return Promise.resolve({ version: '1.2.3' });
    if (method === 'path.list') return Promise.resolve({ paths: ['/first', "/a'b"] });
    return Promise.resolve({});
  });
  mocks.webPrompt.mockResolvedValue("C:/a'b");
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
describe('low-coverage desktop hosts', () => {
  it('opens, displays and dismisses the About dialog from the notebook menu', async () => {
    await act(async () =>
      root.render(
        <>
          <AboutHost />
          <NotebookMenuBar />
        </>
      )
    );
    act(() => button('Help').click());
    act(() => button('About Nelson').click());
    await flush();

    expect(host.textContent).toContain('Version 1.2.3');
    expect(host.querySelector('a[href="https://nelson.example/"]')).toBeTruthy();
    act(() =>
      host
        .querySelector<HTMLElement>('[role="dialog"]')!
        .dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', bubbles: true }))
    );
    expect(host.querySelector('[role="dialog"]')).toBeNull();

    act(() => window.dispatchEvent(new Event(OPEN_ABOUT_EVENT)));
    await flush();
    act(() => host.querySelector<HTMLButtonElement>('.dialog-btn--default')!.click());
    expect(host.querySelector('[role="dialog"]')).toBeNull();
  });

  it('routes notebook document and help menu actions', async () => {
    await act(async () => root.render(<NotebookMenuBar />));
    act(() => button('File').click());
    act(() => button('New Notebook').click());
    expect(mocks.openNotebook).toHaveBeenCalledOnce();

    act(() => button('File').click());
    act(() => button('Open…').click());
    expect(mocks.sendNotebookCommand).toHaveBeenCalledWith('open');
    act(() => button('File').click());
    act(() => button('Run All').click());
    expect(mocks.sendNotebookCommand).toHaveBeenCalledWith('runAll');

    act(() => button('Help').click());
    act(() => button('Notebook Documentation').click());
    expect(mocks.rpc).toHaveBeenCalledWith('term.input', { line: "doc('notebook')" });
  });

  it('filters plots by shape and sends the selected plotting command', async () => {
    await act(async () => root.render(<PlotGalleryHost />));
    act(() => window.dispatchEvent(new CustomEvent(OPEN_PLOTS_EVENT, { detail: {} })));
    expect(host.querySelector('[role="dialog"]')).toBeNull();

    act(() =>
      window.dispatchEvent(
        new CustomEvent(OPEN_PLOTS_EVENT, { detail: { name: 'series', rows: 1, cols: 4 } })
      )
    );
    expect(host.textContent).toContain('Stairs');
    expect(host.textContent).not.toContain('Surface');
    act(() => button('Bar').click());
    expect(mocks.runCommand).toHaveBeenCalledWith('bar(series)');
    expect(host.querySelector('[role="dialog"]')).toBeNull();

    act(() =>
      window.dispatchEvent(
        new CustomEvent(OPEN_PLOTS_EVENT, { detail: { name: 'matrix', rows: 2, cols: 2 } })
      )
    );
    expect(host.textContent).toContain('Surface');
    expect(host.textContent).not.toContain('Stairs');
    act(() => button('Close').click());
  });

  it('edits, applies and resets preferences', async () => {
    await act(async () => root.render(<PreferencesHost />));
    act(() => window.dispatchEvent(new Event(OPEN_PREFS_EVENT)));
    const numbers = host.querySelectorAll<HTMLInputElement>('input[type="number"]');
    change(numbers[0]!, '99');
    change(numbers[2]!, '0');
    act(() => host.querySelector<HTMLInputElement>('input[type="checkbox"]')!.click());
    act(() => button('Apply').click());
    expect(mocks.setPrefs).toHaveBeenCalledWith({
      ...mocks.defaultPrefs,
      consoleFontSize: 40,
      consoleWrap: false,
      editorTabSize: 1,
    });

    act(() => window.dispatchEvent(new Event(OPEN_PREFS_EVENT)));
    act(() => button('Reset interface').click());
    await flush();
    expect(mocks.resetInterfacePreferences).toHaveBeenCalledOnce();
    expect(mocks.setPrefs).toHaveBeenCalledWith(mocks.defaultPrefs);
    expect(mocks.setShellVisibility).toHaveBeenCalledWith('toolbar', true);
    expect(mocks.setShellVisibility).toHaveBeenCalledWith('rail', true);
    expect(mocks.setShellVisibility).toHaveBeenCalledWith('status', true);
    expect(mocks.requestTheme).toHaveBeenCalledWith('system');
    expect(mocks.showStatusMessage).toHaveBeenCalledWith('Interface preferences reset.');
  });

  it('lists, adds, removes and persists search paths', async () => {
    await act(async () => root.render(<SetPathHost />));
    act(() => window.dispatchEvent(new Event(OPEN_SETPATH_EVENT)));
    await flush();
    expect(host.textContent).toContain('/first');

    act(() => host.querySelector<HTMLButtonElement>('.setpath-list__x')!.click());
    act(() => button('Add Folder…').click());
    await flush();
    act(() => button('Restore Default').click());
    act(() => button('&Save').click());
    expect(mocks.runCommand).toHaveBeenCalledWith("rmpath('/first')");
    expect(mocks.runCommand).toHaveBeenCalledWith("addpath('C:/a''b')");
    expect(mocks.runCommand).toHaveBeenCalledWith('restoredefaultpath()');
    expect(mocks.runCommand).toHaveBeenCalledWith('savepath()');
    expect(mocks.onReady).toBeTypeOf('function');

    act(() => mocks.onReady?.({}));
    await flush();
    expect(mocks.rpc).toHaveBeenCalledWith('path.list');
    act(() => button('Close').click());
  });
});
//=============================================================================
