//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({
  backend: undefined as
    | {
        handle: (
          method: string,
          params: Record<string, unknown>,
          signal: AbortSignal
        ) => Promise<unknown>;
      }
    | undefined,
  emitPush: vi.fn(),
  onAnyPush: vi.fn(),
  removeBackend: vi.fn(),
  rpc: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({
  emitLocalPushValue: mocks.emitPush,
  installLocalRpcBackend: (backend: typeof mocks.backend) => {
    mocks.backend = backend;
    return mocks.removeBackend;
  },
  onAnyPush: mocks.onAnyPush,
  rpc: mocks.rpc,
}));
import {
  installOpenerRpcProxyClient,
  installOpenerRpcProxyHost,
  shouldUseOpenerRpcProxy,
} from '../../src/wasm/windowRpcProxy';
//=============================================================================
function setOpener(opener: Window | null): void {
  Object.defineProperty(window, 'opener', { configurable: true, value: opener });
}
function message(data: unknown, source?: MessageEventSource | null): MessageEvent {
  return new MessageEvent('message', {
    data,
    origin: window.location.origin,
    source: source ?? null,
  });
}
//=============================================================================
beforeEach(() => {
  window.history.replaceState({}, '', '/');
  setOpener(null);
  mocks.rpc.mockResolvedValue({ value: 'ok' });
});
afterEach(() => {
  setOpener(null);
  mocks.backend = undefined;
  vi.clearAllMocks();
});
//=============================================================================
describe('window RPC proxy', () => {
  it('selects the proxy only for a figure window with a distinct opener', () => {
    expect(shouldUseOpenerRpcProxy()).toBe(false);
    const opener = { postMessage: vi.fn() } as unknown as Window;
    setOpener(opener);
    window.history.replaceState({}, '', '/?figure=4');
    expect(shouldUseOpenerRpcProxy()).toBe(true);
  });

  it('forwards client requests and receives responses and pushes', async () => {
    const opener = { postMessage: vi.fn() } as unknown as Window;
    setOpener(opener);
    const remove = installOpenerRpcProxyClient();
    expect(opener.postMessage).toHaveBeenCalledWith(
      { type: 'nelson.rpc.proxy.ready' },
      window.location.origin
    );
    const request = mocks.backend!.handle(
      'workspace.list',
      { path: '/work' },
      new AbortController().signal
    );
    expect(opener.postMessage).toHaveBeenLastCalledWith(
      expect.objectContaining({ type: 'nelson.rpc.proxy.request', id: 1 }),
      window.location.origin
    );
    window.dispatchEvent(
      message({ type: 'nelson.rpc.proxy.response', id: 1, result: { variables: [] } })
    );
    await expect(request).resolves.toEqual({ variables: [] });
    window.dispatchEvent(
      message({ type: 'nelson.rpc.proxy.push', channel: 'figure.updated', payload: { handle: 2 } })
    );
    expect(mocks.emitPush).toHaveBeenCalledWith('figure.updated', { handle: 2 });
    remove();
    expect(mocks.removeBackend).toHaveBeenCalledOnce();
  });

  it('serves host requests and broadcasts engine pushes to registered windows', async () => {
    let emit: ((channel: string, payload: unknown) => void) | undefined;
    mocks.onAnyPush.mockImplementation((callback: (channel: string, payload: unknown) => void) => {
      emit = callback;
      return vi.fn();
    });
    const off = installOpenerRpcProxyHost();
    const client = { postMessage: vi.fn() } as unknown as Window;
    window.dispatchEvent(message({ type: 'nelson.rpc.proxy.ready' }, client));
    window.dispatchEvent(
      message({ type: 'nelson.rpc.proxy.request', id: 3, method: 'ping', params: {} }, client)
    );
    await Promise.resolve();
    expect(mocks.rpc).toHaveBeenCalledWith('ping', {});
    expect(client.postMessage).toHaveBeenCalledWith(
      { type: 'nelson.rpc.proxy.response', id: 3, result: { value: 'ok' } },
      window.location.origin
    );
    emit?.('history.changed', {});
    expect(client.postMessage).toHaveBeenLastCalledWith(
      { type: 'nelson.rpc.proxy.push', channel: 'history.changed', payload: {} },
      window.location.origin
    );
    off();
  });
});
//=============================================================================
