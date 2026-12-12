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
import { afterEach, beforeEach, describe, expect, it } from 'vitest';
import { createRoot, type Root } from 'react-dom/client';
import { DialogHost } from '../../src/components/DialogHost';
//=============================================================================
type Call = (name: string, payload: string) => Promise<string>;
const g = window as unknown as { webui?: { call: Call } };
const wasmGlobal = globalThis as unknown as { __NELSON_WASM__?: boolean };
const mounted: Array<{ root: Root; host: HTMLDivElement }> = [];
let calls: Array<{ method: string; params: Record<string, unknown> }> = [];
//=============================================================================
function installBackend(): void {
  g.webui = {
    call: async (_name, payload) => {
      const request = JSON.parse(payload) as {
        id: number;
        method: string;
        params?: Record<string, unknown>;
      };
      calls.push({ method: request.method, params: request.params ?? {} });
      let result: unknown = {};
      if (request.method === 'fs.list') {
        result = {
          cwd: '/workspace',
          entries: [{ name: 'a.csv', path: '/workspace/a.csv', isDir: false, size: 3 }],
        };
      } else if (request.method === 'fs.upload') {
        result = { ok: true, path: request.params?.path, size: 3 };
      }
      return JSON.stringify({ id: request.id, result });
    },
  };
}
//=============================================================================
async function flush(): Promise<void> {
  for (let i = 0; i < 4; i += 1) {
    await act(async () => {
      await new Promise((resolve) => setTimeout(resolve, 0));
    });
  }
}
//=============================================================================
async function showFileDialog(): Promise<HTMLDivElement> {
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  mounted.push({ root, host });
  await act(async () => root.render(<DialogHost />));
  await act(async () => {
    window.__nelsonPush?.(
      'dialog.show',
      JSON.stringify({
        id: 9,
        kind: 'file',
        title: 'Open File',
        fileMode: 'open',
        fileFilters: ['Data (*.csv)'],
        defaultPath: '/workspace',
      })
    );
  });
  await flush();
  return host;
}
//=============================================================================
// the label goes through the UI catalog, which may print the ellipsis as one character
function importButton(host: HTMLElement): HTMLButtonElement | undefined {
  return Array.from(host.querySelectorAll('button')).find((b) =>
    (b.textContent ?? '').startsWith('From computer')
  );
}
//=============================================================================
beforeEach(() => {
  calls = [];
  installBackend();
});
//=============================================================================
afterEach(async () => {
  delete wasmGlobal.__NELSON_WASM__;
  for (const { root, host } of mounted.splice(0)) {
    await act(async () => root.unmount());
    host.remove();
  }
  delete g.webui;
});
//=============================================================================
describe('DialogHost file dialogs', () => {
  it('replies with the file chosen in the folder', async () => {
    const host = await showFileDialog();
    expect(importButton(host)).toBeUndefined();
    const option = host.querySelector('[role="option"]') as HTMLElement;
    await act(async () => option.dispatchEvent(new MouseEvent('dblclick', { bubbles: true })));
    await flush();

    expect(calls.find((c) => c.method === 'dialog.reply')?.params).toMatchObject({
      id: 9,
      ok: true,
      path: '/workspace/a.csv',
    });
  });

  it('imports a local file into the folder in the browser build', async () => {
    wasmGlobal.__NELSON_WASM__ = true;
    const host = await showFileDialog();
    expect(importButton(host)).toBeDefined();
    const input = host.querySelector(
      '[data-testid="file-picker-import-input"]'
    ) as HTMLInputElement;
    Object.defineProperty(input, 'files', { value: [new File(['1,2'], 'local.csv')] });
    await act(async () => input.dispatchEvent(new Event('change', { bubbles: true })));
    await flush();

    expect(calls.find((c) => c.method === 'fs.upload')?.params).toMatchObject({
      path: '/workspace/local.csv',
    });
    expect(calls.find((c) => c.method === 'dialog.reply')?.params).toMatchObject({
      id: 9,
      ok: true,
      path: '/workspace/local.csv',
    });
  });
});
//=============================================================================
