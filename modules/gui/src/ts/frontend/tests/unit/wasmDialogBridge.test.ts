//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it, vi } from 'vitest';
import type { NelsonWorkerClientApi } from '@nelson/wasm-client';
import { WasmDesktopBackend } from '../../src/wasm/WasmDesktopBackend';
import { onPush } from '../../src/rpc/client';
//=============================================================================
type DialogHandler = (dialog: { id: number; request: Record<string, unknown> }) => void;
//=============================================================================
function dialogClient(): { client: NelsonWorkerClientApi; showDialog: DialogHandler } {
  let handler: DialogHandler = () => undefined;
  const client = {
    evaluate: vi.fn(async () => ({ exitCode: 0, stdout: '', stderr: '', figures: [] })),
    onFigure: vi.fn(() => () => undefined),
    onAudioAction: vi.fn(() => () => undefined),
    onNFlowPartial: vi.fn(() => () => undefined),
    onDebuggerState: vi.fn(() => () => undefined),
    onInputRequest: vi.fn(() => () => undefined),
    onProgress: vi.fn(() => () => undefined),
    onDialogRequest: vi.fn((next: DialogHandler) => {
      handler = next;
      return () => undefined;
    }),
    respondDialog: vi.fn(async () => ({ ok: true as const })),
    terminate: vi.fn(),
  } as unknown as NelsonWorkerClientApi;
  return { client, showDialog: (dialog) => handler(dialog) };
}
//=============================================================================
const signal = new AbortController().signal;
//=============================================================================
describe('WebAssembly dialog bridge', () => {
  it('shows the dialog requested by the worker under the worker id', () => {
    const fixture = dialogClient();
    const backend = new WasmDesktopBackend(fixture.client);
    const shown: unknown[] = [];
    const off = onPush('dialog.show', (payload) => shown.push(payload));

    fixture.showDialog({
      id: 5,
      request: { id: 1, kind: 'file', fileMode: 'open', defaultPath: '/workspace' },
    });

    expect(shown).toEqual([{ id: 5, kind: 'file', fileMode: 'open', defaultPath: '/workspace' }]);
    off();
    backend.dispose();
  });

  it('returns the dialog reply to the worker', async () => {
    const fixture = dialogClient();
    const backend = new WasmDesktopBackend(fixture.client);

    await backend.handle('dialog.reply', { id: 5, ok: true, path: '/workspace/data.csv' }, signal);

    expect(fixture.client.respondDialog).toHaveBeenCalledWith(5, {
      id: 5,
      ok: true,
      path: '/workspace/data.csv',
    });
    backend.dispose();
  });
});
//=============================================================================
