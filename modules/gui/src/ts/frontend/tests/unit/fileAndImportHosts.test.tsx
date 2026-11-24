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
const mocks = vi.hoisted(() => ({ rpc: vi.fn(), runCommand: vi.fn() }));
//=============================================================================
vi.mock('@nelson/dialogs', () => ({
  FilePickerDialog: ({
    onSubmit,
    onCancel,
  }: {
    onSubmit: (path: string) => void;
    onCancel: () => void;
  }) => (
    <div data-testid="picker-dialog">
      <button onClick={() => onSubmit('/picked/out.m')}>Pick</button>
      <button onClick={onCancel}>Cancel picker</button>
    </div>
  ),
}));
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
vi.mock('../../src/desktop/currentDirectory', () => ({
  changeCurrentDirectory: vi.fn(() => Promise.resolve({ cwd: '/picked' })),
  getCurrentDirectory: () => ({ cwd: '/work' }),
}));
vi.mock('../../src/desktop/commands', () => ({
  nelsonStringLiteral: (path: string) => `'${path}'`,
}));
vi.mock('../../src/desktop/engineSession', () => ({ runCommand: mocks.runCommand }));
vi.mock('../../src/desktop/desktop', () => ({ openEditor: vi.fn() }));
vi.mock('../../src/desktop/statusMessage', () => ({ showStatusMessage: vi.fn() }));
vi.mock('../../src/components/DesktopIcon', () => ({ DesktopIcon: () => <span /> }));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, value: unknown) => text.replace('%1', String(value)),
}));
import { DesktopFilePickerHost, requestPath } from '../../src/components/DesktopFilePickerHost';
import { ImportDataHost, OPEN_IMPORT_EVENT } from '../../src/components/ImportDataHost';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  for (let i = 0; i < 8; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function nativeValue(input: HTMLInputElement | HTMLSelectElement, value: string): void {
  const prototype =
    input instanceof HTMLInputElement ? HTMLInputElement.prototype : HTMLSelectElement.prototype;
  Object.getOwnPropertyDescriptor(prototype, 'value')?.set?.call(input, value);
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'fs.dialog.native') return Promise.resolve({ available: false });
    if (method === 'fs.dialog.start') return Promise.resolve({ directory: '/picker' });
    if (method === 'fs.list')
      return Promise.resolve({
        cwd: '/data',
        entries: [
          { name: 'sub', path: '/data/sub', isDir: true },
          { name: 'values.csv', path: '/data/values.csv', isDir: false },
        ],
      });
    if (method === 'fs.download') return Promise.resolve({ data: btoa('a,b\n1,2\n') });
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
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('desktop file and data-import hosts', () => {
  it('falls back from the native picker to the mounted web picker', async () => {
    await act(async () => root.render(<DesktopFilePickerHost />));
    const requested = requestPath({ mode: 'save', title: 'Save', suggestedName: 'out.m' });
    await flush();

    expect(host.querySelector('[data-testid="picker-dialog"]')).toBeTruthy();
    act(() =>
      Array.from(host.querySelectorAll('button'))
        .find((item) => item.textContent === 'Pick')!
        .click()
    );
    await expect(requested).resolves.toBe('/picked/out.m');
    expect(mocks.rpc).toHaveBeenCalledWith('fs.dialog.accept', {
      historyKey: 'desktop.save',
      mode: 'save',
      path: '/picked/out.m',
    });
  });

  it('previews, browses and imports a selected data file', async () => {
    await act(async () => root.render(<ImportDataHost />));
    act(() =>
      window.dispatchEvent(
        new CustomEvent(OPEN_IMPORT_EVENT, { detail: { path: '/data/seed.csv' } })
      )
    );
    await flush();
    expect(host.textContent).toContain('a,b');

    const browse = Array.from(host.querySelectorAll('button')).find(
      (item) => item.textContent === 'Browse…'
    )!;
    act(() => browse.click());
    await flush();
    act(() =>
      Array.from(host.querySelectorAll('li'))
        .find((item) => item.textContent?.includes('values.csv'))!
        .click()
    );
    await flush();

    const select = host.querySelector('select')!;
    nativeValue(select, 'matrix');
    act(() => select.dispatchEvent(new Event('change', { bubbles: true })));
    const importButton = Array.from(host.querySelectorAll('button')).find(
      (item) => item.textContent === 'Import'
    )!;
    act(() => importButton.click());
    expect(mocks.runCommand).toHaveBeenCalledWith("values = readmatrix('/data/values.csv')");
  });
});
//=============================================================================
