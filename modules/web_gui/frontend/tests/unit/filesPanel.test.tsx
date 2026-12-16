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
  changeCurrentDirectory: vi.fn(),
  onPush: vi.fn(() => () => undefined),
  openEditor: vi.fn(),
  refreshCurrentDirectory: vi.fn(),
  rpc: vi.fn(),
  runCommand: vi.fn(),
  showStatusMessage: vi.fn(),
  uploadLocalFiles: vi.fn(),
  webConfirm: vi.fn(),
  webPrompt: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ onPush: mocks.onPush, rpc: mocks.rpc }));
vi.mock('../../src/components/PromptHost', () => ({
  webConfirm: mocks.webConfirm,
  webPrompt: mocks.webPrompt,
}));
vi.mock('../../src/desktop/desktop', () => ({ openEditor: mocks.openEditor }));
vi.mock('../../src/desktop/engineSession', () => ({ runCommand: mocks.runCommand }));
vi.mock('../../src/desktop/currentDirectory', () => ({
  changeCurrentDirectory: mocks.changeCurrentDirectory,
  refreshCurrentDirectory: mocks.refreshCurrentDirectory,
  useCurrentDirectory: () => ({ cwd: '/workspace', separator: '/', recentDirectories: [] }),
}));
vi.mock('../../src/desktop/statusMessage', () => ({ showStatusMessage: mocks.showStatusMessage }));
vi.mock('../../src/desktop/localFiles', () => ({ uploadLocalFiles: mocks.uploadLocalFiles }));
import { FilesPanel } from '../../src/panels/FilesPanel';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  for (let i = 0; i < 4; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function mouse(target: Element, type: string): void {
  act(() => target.dispatchEvent(new MouseEvent(type, { bubbles: true, cancelable: true })));
}
function input(target: HTMLInputElement, value: string): void {
  act(() => {
    const setter = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')?.set;
    setter?.call(target, value);
    target.dispatchEvent(new Event('input', { bubbles: true }));
    target.dispatchEvent(new Event('change', { bubbles: true }));
  });
}
//=============================================================================
beforeEach(() => {
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'fs.list') {
      return Promise.resolve({
        cwd: '/workspace',
        entries: [
          { name: '.hidden', path: '/workspace/.hidden', isDir: false },
          { name: 'script.m', path: '/workspace/script.m', isDir: false },
          { name: 'data.csv', path: '/workspace/data.csv', isDir: false },
          { name: 'folder', path: '/workspace/folder', isDir: true },
        ],
      });
    }
    return Promise.resolve({});
  });
  mocks.refreshCurrentDirectory.mockResolvedValue({});
  mocks.changeCurrentDirectory.mockResolvedValue({ cwd: '/workspace/folder' });
  mocks.webPrompt.mockResolvedValue('new_script.m');
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
//=============================================================================
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.clearAllMocks();
});
//=============================================================================
describe('FilesPanel', () => {
  it('loads the current folder, filters files, and opens a file on double-click', async () => {
    await act(async () => root.render(<FilesPanel />));
    await flush();
    expect(host.textContent).toContain('script.m');
    expect(host.textContent).not.toContain('.hidden');

    const filter = host.querySelector<HTMLInputElement>('.files__filter');
    expect(filter).toBeTruthy();
    input(filter!, '*.m');
    expect(host.querySelectorAll('.file-list li')).toHaveLength(2);
    const script = Array.from(host.querySelectorAll('.file-list li')).find(
      (entry) => entry.textContent?.includes('script.m')
    );
    expect(script).toBeTruthy();
    mouse(script!, 'dblclick');
    expect(mocks.openEditor).toHaveBeenCalledWith('/workspace/script.m');
  });

  it('creates a script from the background context menu and refreshes the list', async () => {
    await act(async () => root.render(<FilesPanel />));
    await flush();
    const list = host.querySelector('.file-list');
    expect(list).toBeTruthy();
    mouse(list!, 'contextmenu');
    const create = Array.from(document.querySelectorAll<HTMLButtonElement>('.ctx-menu button')).find(
      (button) => button.textContent === 'New Script'
    );
    expect(create).toBeTruthy();
    mouse(create!, 'mousedown');
    await flush();

    expect(mocks.rpc).toHaveBeenCalledWith('fs.create', {
      path: '/workspace/new_script.m',
      kind: 'file',
      content: '%% Nelson script\n',
    });
    expect(mocks.openEditor).toHaveBeenCalledWith('/workspace/new_script.m');
    expect(mocks.rpc.mock.calls.filter(([method]) => method === 'fs.list').length).toBeGreaterThan(1);
  });

  it('opens folders through their contextual action', async () => {
    await act(async () => root.render(<FilesPanel />));
    await flush();
    const folder = Array.from(host.querySelectorAll('.file-list li')).find(
      (entry) => entry.textContent?.includes('folder')
    );
    expect(folder).toBeTruthy();
    mouse(folder!, 'contextmenu');
    const open = Array.from(document.querySelectorAll<HTMLButtonElement>('.ctx-menu button')).find(
      (button) => button.textContent?.includes('Open')
    );
    expect(open).toBeTruthy();
    await act(async () => {
      open!.dispatchEvent(new MouseEvent('mousedown', { bubbles: true, cancelable: true }));
      await Promise.resolve();
    });
    expect(mocks.changeCurrentDirectory).toHaveBeenCalledWith('/workspace/folder');
  });
});
//=============================================================================
