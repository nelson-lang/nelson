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
  openEditor: vi.fn(),
  onPush: vi.fn(() => () => undefined),
  rpc: vi.fn(),
  runCommand: vi.fn(),
  sendToConsoleInput: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ onPush: mocks.onPush, rpc: mocks.rpc }));
vi.mock('../../src/desktop/consoleBus', () => ({ sendToConsoleInput: mocks.sendToConsoleInput }));
vi.mock('../../src/desktop/engineSession', () => ({ runCommand: mocks.runCommand }));
vi.mock('../../src/desktop/desktop', () => ({ openEditor: mocks.openEditor }));
import { HistoryPanel } from '../../src/panels/HistoryPanel';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  await act(async () => {
    await Promise.resolve();
  });
}
function mouse(target: Element, type: string): void {
  act(() => target.dispatchEvent(new MouseEvent(type, { bubbles: true, cancelable: true })));
}
//=============================================================================
beforeEach(() => {
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'history.list') return Promise.resolve({ entries: ['a = 1', '%% section'] });
    if (method === 'fs.cwd') return Promise.resolve({ cwd: '/workspace' });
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
  vi.clearAllMocks();
});
//=============================================================================
describe('HistoryPanel', () => {
  it('loads, filters, and reruns a history command while preserving markers', async () => {
    await act(async () => root.render(<HistoryPanel />));
    await flush();

    const entries = host.querySelectorAll('li');
    expect(entries).toHaveLength(2);
    expect(entries[1].className).toContain('history-list__marker');
    mouse(entries[0], 'dblclick');
    mouse(entries[1], 'dblclick');
    expect(mocks.runCommand).toHaveBeenCalledWith('a = 1');
    expect(mocks.runCommand).toHaveBeenCalledOnce();

    const filter = host.querySelector<HTMLInputElement>('input');
    act(() => {
      const setter = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')?.set;
      setter?.call(filter, 'section');
      filter!.dispatchEvent(new Event('input', { bubbles: true }));
      filter!.dispatchEvent(new Event('change', { bubbles: true }));
    });
    expect(host.querySelectorAll('li')).toHaveLength(1);
    expect(host.textContent).toContain('%% section');
  });

  it('creates a script and exposes the contextual actions for a command', async () => {
    await act(async () => root.render(<HistoryPanel />));
    await flush();
    const command = host.querySelector('li');
    expect(command).toBeTruthy();
    mouse(command!, 'contextmenu');
    await flush();

    const create = Array.from(
      document.querySelectorAll<HTMLButtonElement>('.ctx-menu button')
    ).find((button) => button.textContent === 'Create Script');
    expect(create).toBeTruthy();
    mouse(create!, 'mousedown');
    await flush();

    expect(mocks.rpc).toHaveBeenCalledWith('fs.create', {
      path: '/workspace/from_history.m',
      kind: 'file',
      content: '%% Script from history\na = 1\n',
    });
    expect(mocks.openEditor).toHaveBeenCalledWith('/workspace/from_history.m');
  });
});
//=============================================================================
