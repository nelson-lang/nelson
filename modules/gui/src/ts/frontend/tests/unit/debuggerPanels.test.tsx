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
const mocks = vi.hoisted(() => ({ rpc: vi.fn(), openEditor: vi.fn() }));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ onPush: vi.fn(() => () => undefined), rpc: mocks.rpc }));
vi.mock('../../src/desktop/engineSession', () => ({ onEngineReady: vi.fn(() => () => undefined) }));
vi.mock('../../src/desktop/desktop', () => ({ openEditor: mocks.openEditor }));
vi.mock('../../src/desktop/paths', () => ({
  baseName: (path: string) => path.split(/[\\/]/).pop() ?? path,
}));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  subscribeTranslations: () => () => undefined,
}));
import { BreakpointsPanel } from '../../src/panels/BreakpointsPanel';
import { CallStackPanel } from '../../src/panels/CallStackPanel';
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
function nativeValue(input: HTMLInputElement, value: string): void {
  Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')?.set?.call(input, value);
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.rpc.mockImplementation((method: string, params?: Record<string, unknown>) => {
    if (method === 'debugger.listBreakpoints') {
      return Promise.resolve({
        breakpoints: [
          {
            id: 1,
            file: 'C:/work/demo.m',
            function: 'demo',
            line: 4,
            enabled: true,
            condition: '',
          },
        ],
        errorBreakpoints: { error: false, caughtError: false },
        revision: 1,
      });
    }
    if (method === 'debugger.setBreakpoint' && params?.condition === 'invalid')
      return Promise.resolve({ error: 'Invalid condition' });
    if (method === 'debugger.state') {
      return Promise.resolve({
        paused: true,
        stack: [{ file: 'C:/work/demo.m', line: 4, function: 'demo' }],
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
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('Debugger panels', () => {
  it('edits and clears breakpoints through the Breakpoints panel', async () => {
    await act(async () => root.render(<BreakpointsPanel />));
    await flush();

    const row = host.querySelector('tbody tr:not(.bp-panel__empty)')!;
    act(() => row.dispatchEvent(new MouseEvent('click', { bubbles: true })));
    const checkbox = row.querySelector<HTMLInputElement>('input[type="checkbox"]')!;
    act(() => checkbox.click());
    expect(mocks.rpc).toHaveBeenCalledWith('debugger.setBreakpoint', {
      file: 'C:/work/demo.m',
      line: 4,
      enabled: false,
    });

    const condition = row.querySelectorAll('td')[4]!;
    act(() => condition.dispatchEvent(new MouseEvent('dblclick', { bubbles: true })));
    const editor = host.querySelector<HTMLInputElement>('.bp-panel__condition-input')!;
    nativeValue(editor, 'invalid');
    act(() => editor.dispatchEvent(new Event('input', { bubbles: true })));
    act(() => {
      editor.focus();
      editor.blur();
    });
    await flush();
    expect(host.textContent).toContain('Invalid condition');

    const clearAll = Array.from(host.querySelectorAll('button')).find(
      (item) => item.textContent === 'Clear All'
    )!;
    act(() => clearAll.click());
    expect(mocks.rpc).toHaveBeenCalledWith('debugger.removeAllBreakpoints', {});
  });

  it('opens the current call-stack frame in the editor', async () => {
    await act(async () => root.render(<CallStackPanel />));
    await flush();

    const frame = host.querySelector('li')!;
    expect(frame.textContent).toContain('demo');
    act(() => frame.dispatchEvent(new MouseEvent('click', { bubbles: true })));
    expect(mocks.openEditor).toHaveBeenCalledWith('C:/work/demo.m', 4);
  });
});
//=============================================================================
