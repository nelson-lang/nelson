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
  rpc: vi.fn(),
  runCommand: vi.fn(),
  webPrompt: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ onPush: mocks.onPush, rpc: mocks.rpc }));
vi.mock('../../src/components/PromptHost', () => ({ webPrompt: mocks.webPrompt }));
vi.mock('../../src/desktop/engineSession', () => ({ runCommand: mocks.runCommand }));
import { VariableEditorPanel } from '../../src/panels/VariableEditorPanel';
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
    if (method === 'var.open') {
      return Promise.resolve({
        name: 'a',
        className: 'double',
        kind: 'matrix',
        rows: 2,
        cols: 2,
        columns: [],
        editable: true,
      });
    }
    if (method === 'var.getBlock')
      return Promise.resolve({
        cells: [
          [1, 2],
          [3, 4],
        ],
      });
    return Promise.resolve({});
  });
  mocks.webPrompt.mockResolvedValue('copy_of_a');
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
describe('VariableEditorPanel', () => {
  it('loads a matrix, updates an edited cell, and records the replacement', async () => {
    const setTitle = vi.fn();
    await act(async () => root.render(<VariableEditorPanel name="a" panelApi={{ setTitle }} />));
    await flush();

    expect(host.textContent).toContain('2×2 double');
    expect(setTitle).toHaveBeenCalledWith('a [double 2×2]');
    const first = host.querySelector<HTMLTableCellElement>('td');
    expect(first).toBeTruthy();
    mouse(first!, 'dblclick');
    const editor = host.querySelector<HTMLInputElement>('.grid__input');
    expect(editor).toBeTruthy();
    input(editor!, '9');
    act(() => editor!.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true })));
    await flush();

    expect(mocks.rpc).toHaveBeenCalledWith('var.replace', {
      name: 'a',
      values: [
        [9, 2],
        [3, 4],
      ],
    });
  });

  it('adds a row from the cell context menu and can create a variable from a selection', async () => {
    await act(async () => root.render(<VariableEditorPanel name="a" />));
    await flush();
    const first = host.querySelector<HTMLTableCellElement>('td');
    expect(first).toBeTruthy();
    mouse(first!, 'click');
    mouse(first!, 'contextmenu');
    const insertBelow = Array.from(host.querySelectorAll<HTMLElement>('.console-menu__item')).find(
      (item) => item.textContent === 'Insert row below'
    );
    expect(insertBelow).toBeTruthy();
    mouse(insertBelow!, 'mousedown');
    await flush();
    expect(mocks.rpc).toHaveBeenCalledWith('var.replace', {
      name: 'a',
      values: [
        [1, 2],
        [0, 0],
        [3, 4],
      ],
    });

    const create = host.querySelector<HTMLButtonElement>(
      '[title="Create variable from selection"]'
    );
    expect(create).toBeTruthy();
    mouse(create!, 'click');
    await flush();
    expect(mocks.runCommand).toHaveBeenCalledWith('copy_of_a = a(1, 1);');
  });
});
//=============================================================================
