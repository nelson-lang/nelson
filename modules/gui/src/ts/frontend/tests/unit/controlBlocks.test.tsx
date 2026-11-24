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
const mocks = vi.hoisted(() => ({ rpc: vi.fn(), runWithMode: vi.fn(), updateBlock: vi.fn() }));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
vi.mock('../../src/notebook/context', () => ({ useNotebook: () => ({}) }));
vi.mock('../../src/notebook/runMode', () => ({ runWithMode: mocks.runWithMode }));
vi.mock('../../src/notebook/blocks/ControlConfig', () => ({
  ControlConfig: () => <span data-testid="config" />,
}));
vi.mock('../../src/desktop/paths', () => ({
  baseName: (path: string) => path.split(/[\\/]/).pop() ?? path,
}));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, value: unknown) => text.replace('%1', String(value)),
}));
import {
  ButtonCell,
  CheckboxCell,
  ColorPickerCell,
  DatePickerCell,
  DropdownCell,
  FileBrowserCell,
  NumberFieldCell,
  RangeSliderCell,
  StateButtonCell,
  TextFieldCell,
  VariableSelectorCell,
} from '../../src/notebook/blocks/ControlBlocks';
//=============================================================================
type Block = { id: string; props: Record<string, unknown> };
const editor = { updateBlock: mocks.updateBlock };
const block = (id: string, props: Record<string, unknown>): Block => ({ id, props });
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  for (let i = 0; i < 6; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function change(
  input: HTMLInputElement | HTMLSelectElement,
  value: string,
  event = 'change'
): void {
  const prototype =
    input instanceof HTMLInputElement ? HTMLInputElement.prototype : HTMLSelectElement.prototype;
  Object.getOwnPropertyDescriptor(prototype, 'value')?.set?.call(input, value);
  act(() => input.dispatchEvent(new Event(event, { bubbles: true })));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'var.open') return Promise.resolve({ rows: 1, cols: 2 });
    if (method === 'var.getBlock') return Promise.resolve({ cells: [['one', 'two']] });
    if (method === 'workspace.list')
      return Promise.resolve({ variables: [{ name: 'A' }, { name: 'B' }] });
    if (method === 'fs.dialog.native')
      return Promise.resolve({ available: true, path: 'C:/work/input.csv' });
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
describe('Notebook control blocks', () => {
  it('persists scalar, choice, boolean, text, color and date controls before running', async () => {
    const number = block('number', { label: 'N', varName: 'n', value: 1, min: 0, max: 9, step: 1 });
    const choice = block('choice', {
      label: 'K',
      varName: 'k',
      value: 'one',
      optionsVar: 'choices',
    });
    const checked = block('check', { label: 'Flag', varName: 'flag', checked: false });
    const state = block('state', { label: 'State', varName: 'state', on: false });
    const text = block('text', { label: 'Text', varName: 'text', value: 'old' });
    const color = block('color', { label: 'Color', varName: 'color', value: '#000000' });
    const date = block('date', { label: 'Date', varName: 'date', value: '2026-01-01' });
    await act(async () =>
      root.render(
        <>
          <NumberFieldCell block={number} editor={editor} />
          <DropdownCell block={choice} editor={editor} />
          <CheckboxCell block={checked} editor={editor} />
          <StateButtonCell block={state} editor={editor} />
          <TextFieldCell block={text} editor={editor} />
          <ColorPickerCell block={color} editor={editor} />
          <DatePickerCell block={date} editor={editor} />
        </>
      )
    );
    await flush();

    const inputs = host.querySelectorAll('input');
    change(inputs[0]!, '4');
    change(host.querySelector('select')!, 'two');
    act(() => inputs[1]!.dispatchEvent(new Event('change', { bubbles: true })));
    act(() =>
      Array.from(host.querySelectorAll('button'))
        .find((item) => item.textContent?.includes('State'))!
        .click()
    );
    change(inputs[2]!, 'new');
    act(() => inputs[2]!.dispatchEvent(new Event('blur', { bubbles: true })));
    change(inputs[3]!, '#ff0000');
    change(inputs[4]!, '2026-02-03');

    expect(mocks.updateBlock).toHaveBeenCalledWith(number, { props: { value: 4 } });
    expect(mocks.updateBlock).toHaveBeenCalledWith(choice, { props: { value: 'two' } });
    expect(mocks.updateBlock).toHaveBeenCalledWith(state, { props: { on: true } });
    expect(mocks.runWithMode).toHaveBeenCalledWith(expect.anything(), 'all', 'date');
  });

  it('runs buttons, range controls, file selection and workspace variable selection', async () => {
    const run = block('run', { caption: 'Run now', runMode: 'section' });
    const range = block('range', {
      label: 'Range',
      varName: 'r',
      low: 8,
      high: 2,
      min: 0,
      max: 10,
      step: 1,
      runOn: 'release',
    });
    const file = block('file', { label: 'File', varName: 'f', filename: '' });
    const variable = block('variable', { label: 'Variable', varName: 'v', value: '' });
    await act(async () =>
      root.render(
        <>
          <ButtonCell block={run} editor={editor} />
          <RangeSliderCell block={range} editor={editor} />
          <FileBrowserCell block={file} editor={editor} />
          <VariableSelectorCell block={variable} editor={editor} />
        </>
      )
    );
    await flush();

    act(() =>
      Array.from(host.querySelectorAll('button'))
        .find((item) => item.textContent === 'Run now')!
        .click()
    );
    const rangeInputs = host.querySelectorAll<HTMLInputElement>('input[type="range"]');
    change(rangeInputs[0]!, '6', 'input');
    act(() => rangeInputs[0]!.dispatchEvent(new Event('pointerup', { bubbles: true })));
    act(() =>
      Array.from(host.querySelectorAll('button'))
        .find((item) => item.textContent === 'Browse…')!
        .click()
    );
    await flush();
    change(host.querySelector('select')!, 'B');

    expect(mocks.runWithMode).toHaveBeenCalledWith(expect.anything(), 'section', 'run');
    expect(mocks.updateBlock).toHaveBeenCalledWith(range, { props: { low: 2, high: 6 } });
    expect(mocks.updateBlock).toHaveBeenCalledWith(file, {
      props: { filename: 'input.csv', value: 'C:/work/input.csv' },
    });
    expect(mocks.updateBlock).toHaveBeenCalledWith(variable, { props: { value: 'B' } });
  });
});
//=============================================================================
