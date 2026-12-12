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
import { afterEach, describe, expect, it, vi } from 'vitest';
import { createRoot, type Root } from 'react-dom/client';
import {
  FilePickerDialog,
  parseFileFilters,
  type FilePickerDialogProps,
  type FilePickerListResult,
} from '@nelson/dialogs';
//=============================================================================
const mounted: Array<{ root: Root; host: HTMLDivElement }> = [];
//=============================================================================
const listDir = async (): Promise<FilePickerListResult> => ({
  cwd: '/workspace',
  entries: [
    { name: 'data', path: '/workspace/data', isDir: true, size: 0 },
    { name: 'a.csv', path: '/workspace/a.csv', isDir: false, size: 3 },
    { name: 'b.m', path: '/workspace/b.m', isDir: false, size: 4 },
    { name: 'c.txt', path: '/workspace/c.txt', isDir: false, size: 5 },
  ],
});
//=============================================================================
async function showPicker(props: Partial<FilePickerDialogProps>): Promise<HTMLDivElement> {
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  mounted.push({ root, host });
  await act(async () =>
    root.render(
      <FilePickerDialog
        mode="open"
        defaultPath="/workspace"
        listDir={listDir}
        onSubmit={() => undefined}
        onCancel={() => undefined}
        {...props}
      />
    )
  );
  await act(async () => {
    await new Promise((resolve) => setTimeout(resolve, 0));
  });
  return host;
}
//=============================================================================
function shownNames(host: HTMLElement): string[] {
  return Array.from(host.querySelectorAll('[role="option"]')).map((option) =>
    (option.textContent ?? '').replace(/^\S+\s/, '')
  );
}
//=============================================================================
function buttonByText(host: HTMLElement, text: string): HTMLButtonElement | undefined {
  return Array.from(host.querySelectorAll('button')).find((b) => b.textContent === text);
}
//=============================================================================
afterEach(async () => {
  for (const { root, host } of mounted.splice(0)) {
    await act(async () => root.unmount());
    host.remove();
  }
});
//=============================================================================
describe('parseFileFilters', () => {
  it('reads labelled groups, patterns and plain extensions', () => {
    expect(parseFileFilters(['Data (*.csv;*.TXT);;All Files (*)'])).toEqual([
      { label: 'Data (*.csv;*.TXT)', suffixes: ['.csv', '.txt'] },
      { label: 'All Files (*)', suffixes: null },
    ]);
    expect(parseFileFilters(['*.m'])).toEqual([{ label: '*.m', suffixes: ['.m'] }]);
    expect(parseFileFilters(['.nflow', '.json'])).toEqual([
      { label: '.nflow, .json', suffixes: ['.nflow', '.json'] },
    ]);
    expect(parseFileFilters(['*'])).toEqual([{ label: '*', suffixes: null }]);
    expect(parseFileFilters([])).toEqual([]);
    expect(parseFileFilters(undefined)).toEqual([]);
  });
});
//=============================================================================
describe('FilePickerDialog filters', () => {
  it('shows the files of the first group and switches group from the type list', async () => {
    const host = await showPicker({ filters: ['Data (*.csv);;Scripts (*.m);;All Files (*)'] });
    expect(shownNames(host)).toEqual(['data', 'a.csv']);

    const select = host.querySelector('select') as HTMLSelectElement;
    expect(Array.from(select.options).map((o) => o.textContent)).toEqual([
      'Data (*.csv)',
      'Scripts (*.m)',
      'All Files (*)',
    ]);
    await act(async () => {
      select.value = '1';
      select.dispatchEvent(new Event('change', { bubbles: true }));
    });
    expect(shownNames(host)).toEqual(['data', 'b.m']);
    await act(async () => {
      select.value = '2';
      select.dispatchEvent(new Event('change', { bubbles: true }));
    });
    expect(shownNames(host)).toEqual(['data', 'a.csv', 'b.m', 'c.txt']);
  });

  it('shows every file for the default all files filter without a type list', async () => {
    const host = await showPicker({ filters: ['All Files (*)'] });
    expect(shownNames(host)).toEqual(['data', 'a.csv', 'b.m', 'c.txt']);
    expect(host.querySelector('select')).toBeNull();
  });
});
//=============================================================================
describe('FilePickerDialog import from the computer', () => {
  it('is offered only in open mode when the host can import', async () => {
    const importFile = vi.fn(async () => '/workspace/x.csv');
    expect(buttonByText(await showPicker({}), 'From computer...')).toBeUndefined();
    expect(
      buttonByText(await showPicker({ mode: 'save', importFile }), 'From computer...')
    ).toBeUndefined();
    expect(
      buttonByText(await showPicker({ mode: 'dir', importFile }), 'From computer...')
    ).toBeUndefined();
    expect(buttonByText(await showPicker({ importFile }), 'From computer...')).toBeDefined();
  });

  it('copies the chosen file into the folder shown and submits its new path', async () => {
    const importFile = vi.fn(async (file: File, directory: string) => `${directory}/${file.name}`);
    const onSubmit = vi.fn();
    const host = await showPicker({ importFile, onSubmit, filters: ['Data (*.csv;*.txt)'] });
    const input = host.querySelector(
      '[data-testid="file-picker-import-input"]'
    ) as HTMLInputElement;
    expect(input.accept).toBe('.csv,.txt');
    const click = vi.spyOn(input, 'click').mockImplementation(() => undefined);
    await act(async () => buttonByText(host, 'From computer...')?.click());
    expect(click).toHaveBeenCalled();

    const file = new File(['1,2'], 'local.csv', { type: 'text/csv' });
    Object.defineProperty(input, 'files', { value: [file] });
    await act(async () => {
      input.dispatchEvent(new Event('change', { bubbles: true }));
      await new Promise((resolve) => setTimeout(resolve, 0));
    });

    expect(importFile).toHaveBeenCalledWith(file, '/workspace');
    expect(onSubmit).toHaveBeenCalledWith('/workspace/local.csv');
  });

  it('reports an import failure and stays open', async () => {
    const importFile = vi.fn(async () => {
      throw new Error('browser import exceeds the 10-byte limit');
    });
    const onSubmit = vi.fn();
    const host = await showPicker({ importFile, onSubmit });
    const input = host.querySelector(
      '[data-testid="file-picker-import-input"]'
    ) as HTMLInputElement;
    Object.defineProperty(input, 'files', { value: [new File(['x'], 'big.bin')] });
    await act(async () => {
      input.dispatchEvent(new Event('change', { bubbles: true }));
      await new Promise((resolve) => setTimeout(resolve, 0));
    });

    expect(onSubmit).not.toHaveBeenCalled();
    expect(host.querySelector('[role="alert"]')?.textContent).toBe(
      'browser import exceeds the 10-byte limit'
    );
  });
});
//=============================================================================
