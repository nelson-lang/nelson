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
  onPush: vi.fn(() => () => undefined),
  openVariable: vi.fn(),
  rpc: vi.fn(),
  runCommand: vi.fn(),
  webPrompt: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ onPush: mocks.onPush, rpc: mocks.rpc }));
vi.mock('../../src/components/PromptHost', () => ({ webPrompt: mocks.webPrompt }));
vi.mock('../../src/desktop/desktop', () => ({ openVariable: mocks.openVariable }));
vi.mock('../../src/desktop/engineSession', () => ({ runCommand: mocks.runCommand }));
import { WorkspacePanel } from '../../src/panels/WorkspacePanel';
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
  localStorage.clear();
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'workspace.list') {
      return Promise.resolve({
        variables: [
          { name: 'signal', value: '[1 2 3]', size: [1, 3], bytes: 24, className: 'double' },
          { name: 'table', value: '[2x2]', size: [2, 2], bytes: 32, className: 'double' },
        ],
      });
    }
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
describe('WorkspacePanel', () => {
  it('loads variables, filters them, and opens the selected variable', async () => {
    await act(async () => root.render(<WorkspacePanel />));
    await flush();
    expect(host.textContent).toContain('signal');
    const filter = host.querySelector<HTMLInputElement>('.ws-filter');
    expect(filter).toBeTruthy();
    input(filter!, 'table');
    expect(host.querySelectorAll('tbody tr')).toHaveLength(1);
    mouse(host.querySelector('tbody tr')!, 'dblclick');
    expect(mocks.openVariable).toHaveBeenCalledWith('table');
  });

  it('runs a plotting action from the contextual menu of a numeric vector', async () => {
    await act(async () => root.render(<WorkspacePanel />));
    await flush();
    const signal = Array.from(host.querySelectorAll('tbody tr')).find((row) =>
      row.textContent?.includes('signal')
    );
    expect(signal).toBeTruthy();
    mouse(signal!, 'contextmenu');
    const plot = Array.from(document.querySelectorAll<HTMLButtonElement>('.ctx-menu button')).find(
      (button) => button.textContent === 'Plot'
    );
    expect(plot).toBeTruthy();
    mouse(plot!, 'mousedown');
    expect(mocks.runCommand).toHaveBeenCalledWith('plot(signal)');
  });

  it('persists a column visibility change made from the table header', async () => {
    await act(async () => root.render(<WorkspacePanel />));
    await flush();
    const header = host.querySelector('thead tr');
    expect(header).toBeTruthy();
    mouse(header!, 'contextmenu');
    const bytes = Array.from(document.querySelectorAll<HTMLButtonElement>('.ctx-menu button')).find(
      (button) => button.textContent === 'Bytes'
    );
    expect(bytes).toBeTruthy();
    mouse(bytes!, 'mousedown');
    await flush();
    expect(host.querySelector('thead')?.textContent).toContain('Bytes');
    expect(localStorage.getItem('nelson-webview.ws.cols')).toContain('bytes');
  });
});
//=============================================================================
