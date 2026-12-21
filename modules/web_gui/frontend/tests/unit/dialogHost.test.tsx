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
  handlers: new Map<string, (payload: unknown) => void>(),
  rpc: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({
  onPush: (name: string, handler: (payload: unknown) => void) => {
    mocks.handlers.set(name, handler);
    return () => mocks.handlers.delete(name);
  },
  rpc: mocks.rpc,
}));
vi.mock('@nelson/dialogs', () => ({
  FilePickerDialog: ({
    onCancel,
    onSubmit,
  }: {
    onCancel: () => void;
    onSubmit: (path: string) => void;
  }) => (
    <div data-testid="file-picker">
      <button onClick={() => onSubmit('/work/chosen.m')}>Choose file</button>
      <button onClick={onCancel}>Cancel picker</button>
    </div>
  ),
}));
vi.mock('../../src/components/DesktopIcon', () => ({ DesktopIcon: () => <span /> }));
vi.mock('../../src/i18n', () => ({ t: (text: string) => text }));
import { DialogHost } from '../../src/components/DialogHost';
//=============================================================================
let host: HTMLDivElement;
let root: Root;
function show(request: Record<string, unknown>): void {
  act(() => mocks.handlers.get('dialog.show')?.(request));
}
function button(label: string): HTMLButtonElement {
  return Array.from(host.querySelectorAll('button')).find((item) => item.textContent === label)!;
}
function setValue(
  input: HTMLInputElement | HTMLTextAreaElement | HTMLSelectElement,
  value: string
): void {
  const prototype =
    input instanceof HTMLTextAreaElement
      ? HTMLTextAreaElement.prototype
      : input instanceof HTMLSelectElement
        ? HTMLSelectElement.prototype
        : HTMLInputElement.prototype;
  Object.getOwnPropertyDescriptor(prototype, 'value')?.set?.call(input, value);
  act(() => input.dispatchEvent(new Event('change', { bubbles: true })));
}
//=============================================================================
beforeEach(async () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.handlers.clear();
  mocks.rpc.mockResolvedValue({});
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
  await act(async () => root.render(<DialogHost />));
});
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('DialogHost', () => {
  it('submits input fields only with Ctrl+Enter and can cancel with Escape', () => {
    show({
      buttons: [],
      defaultButton: 'OK',
      fields: [
        { lines: 1, prompt: 'Name', value: 'alpha' },
        { lines: 2, prompt: 'Notes', value: 'first' },
      ],
      icon: 'info',
      id: 1,
      kind: 'input',
      message: '',
      title: 'Input',
    });
    const inputs = host.querySelectorAll<HTMLInputElement | HTMLTextAreaElement>('input, textarea');
    setValue(inputs[0]!, 'beta');
    setValue(inputs[1]!, 'second');
    act(() =>
      host
        .querySelector('[role="dialog"]')!
        .dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'Enter' }))
    );
    expect(mocks.rpc).not.toHaveBeenCalled();
    act(() =>
      host
        .querySelector('[role="dialog"]')!
        .dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, ctrlKey: true, key: 'Enter' }))
    );
    expect(mocks.rpc).toHaveBeenCalledWith('dialog.reply', {
      id: 1,
      ok: true,
      values: ['beta', 'second'],
    });

    show({
      buttons: [],
      defaultButton: '',
      fields: [],
      icon: '',
      id: 2,
      kind: 'message',
      message: 'x',
      title: 'X',
    });
    act(() =>
      host
        .querySelector('[role="dialog"]')!
        .dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'Escape' }))
    );
    expect(mocks.rpc).toHaveBeenCalledWith('dialog.reply', {
      button: '',
      id: 2,
      ok: false,
      values: [],
    });
  });

  it('returns selected list indices for multi-select and a double-clicked item', () => {
    show({
      buttons: [],
      defaultButton: '',
      fields: [],
      icon: '',
      id: 3,
      initialSelection: [2],
      items: ['one', 'two', 'three'],
      kind: 'list',
      message: 'Choose',
      multiSelect: true,
      title: 'List',
    });
    const options = host.querySelectorAll<HTMLElement>('[role="option"]');
    act(() => options[0]!.click());
    act(() => options[1]!.click());
    act(() => button('OK').click());
    expect(mocks.rpc).toHaveBeenCalledWith('dialog.reply', {
      id: 3,
      ok: true,
      selectedIndices: [1],
    });

    show({
      buttons: [],
      defaultButton: '',
      fields: [],
      icon: '',
      id: 4,
      items: ['one', 'two'],
      kind: 'list',
      message: '',
      multiSelect: false,
      title: 'List',
    });
    act(() =>
      host
        .querySelectorAll<HTMLElement>('[role="option"]')[1]!
        .dispatchEvent(new MouseEvent('dblclick', { bubbles: true }))
    );
    expect(mocks.rpc).toHaveBeenCalledWith('dialog.reply', {
      id: 4,
      ok: true,
      selectedIndices: [2],
    });
  });

  it('submits configured color and font choices', () => {
    show({
      buttons: [],
      defaultButton: '',
      defaultPath: '#010203',
      fields: [],
      icon: '',
      id: 5,
      kind: 'color',
      message: '',
      title: 'Color',
    });
    setValue(host.querySelector<HTMLInputElement>('input[type="color"]')!, '#112233');
    act(() => button('OK').click());
    expect(mocks.rpc).toHaveBeenCalledWith('dialog.reply', { id: 5, ok: true, path: '#112233' });

    show({
      buttons: [],
      defaultButton: '',
      fields: [],
      fontBold: false,
      fontFamily: 'Fira Custom',
      fontItalic: false,
      fontSize: 18,
      icon: '',
      id: 6,
      kind: 'font',
      message: '',
      title: 'Font',
    });
    const checks = host.querySelectorAll<HTMLInputElement>('input[type="checkbox"]');
    setValue(host.querySelector<HTMLInputElement>('input[type="number"]')!, '20');
    act(() => checks[0]!.click());
    act(() => checks[1]!.click());
    act(() => button('OK').click());
    expect(mocks.rpc).toHaveBeenCalledWith('dialog.reply', {
      id: 6,
      ok: true,
      values: ['Fira Custom', '20', 'bold', 'italic'],
    });
  });

  it('handles questions, preferences, transient messages and the file picker', () => {
    show({
      buttons: ['No', 'Yes'],
      defaultButton: 'Yes',
      fields: [],
      icon: 'question',
      id: 7,
      kind: 'question',
      message: 'Continue?',
      title: 'Question',
    });
    act(() => button('Yes').click());
    expect(mocks.rpc).toHaveBeenCalledWith('dialog.reply', { button: 'Yes', id: 7, ok: true });

    show({
      buttonValues: ['off', 'on'],
      buttons: ['No', 'Yes'],
      checkboxState: false,
      checkboxText: 'Remember',
      checkboxVisible: true,
      defaultButton: 'Yes',
      extraButtons: ['Later'],
      fields: [],
      helpString: 'Help',
      icon: 'warning',
      id: 8,
      kind: 'preference',
      message: 'Preferences',
      title: 'Preference',
    });
    act(() => host.querySelector<HTMLInputElement>('input[type="checkbox"]')!.click());
    act(() => button('Help').click());
    expect(mocks.rpc).toHaveBeenCalledWith('dialog.reply', {
      checkboxChecked: true,
      help: true,
      id: 8,
      ok: true,
    });

    act(() =>
      mocks.handlers.get('dialog.message')?.({ icon: 'success', message: 'Done', title: '' })
    );
    expect(host.textContent).toContain('Done');
    act(() => button('OK').click());
    expect(host.querySelector('[role="dialog"]')).toBeNull();

    show({
      buttons: [],
      defaultPath: '/work',
      defaultButton: '',
      fields: [],
      fileMode: 'open',
      icon: '',
      id: 9,
      kind: 'file',
      message: '',
      title: 'Open',
    });
    act(() => button('Choose file').click());
    expect(mocks.rpc).toHaveBeenCalledWith('dialog.reply', {
      id: 9,
      ok: true,
      path: '/work/chosen.m',
    });
  });
});
//=============================================================================
