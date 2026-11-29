//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// RPC client for the nelson-gui backend.
//
// Transport = WebUI (webui_bind + civetweb). The backend binds a single
// `rpc` function; every request is one JSON envelope:
//     { id, method, params }  ->  { id, result }  |  { id, error }
//
// Server -> client push (e.g. terminal output) arrives through a global
// `window.__nelsonPush(channel, payloadJson)` that the backend invokes via
// webui_script. Panels subscribe with `onPush(channel, cb)`.
//
// When `webui.js` is absent (standalone `npm run dev`), a mock backend is
// used so the UI is runnable without the C++ engine.
import { abortableSleep, withDeadline } from './deadline';
import type { DeadlineOptions } from './deadline';
import type { FigureDisplayListResult } from './types';
import { FigureImagePayloadCache } from '../panels/figureImagePayloadCache';
import { decodeBinaryFigureFrame } from './binaryFrame';
import { resolveFigureFrameBlobs, type FigureFrameBlobStore } from './figureFrameBlobs';
//=============================================================================
export type RpcParams = Record<string, unknown> | undefined;
// `signal` / `timeoutMs` bound how long the caller waits (retries included);
// the engine is not told to cancel.
export type RpcOptions = DeadlineOptions;
interface WebUiGlobal {
  call(name: string, payload: string): Promise<string>;
}
//=============================================================================
declare global {
  interface Window {
    webui?: WebUiGlobal;
    __nelsonPush?: (channel: string, payloadJson: string) => void;
    __nelsonBin?: (bytes: Uint8Array) => void;
    // Boot splash controls defined inline in index.html (absent in tests/dev HTML).
    __nelsonBoot?: { set: (percent: number) => void; done: () => void };
  }
}
//=============================================================================
type PushHandler = (payload: unknown) => void;
const pushHandlers = new Map<string, Set<PushHandler>>();
const anyPushHandlers = new Set<(channel: string, payload: unknown) => void>();
const figureImagePayloads = new FigureImagePayloadCache();
// Blobs of the last pushed frame of each figure: the next pushed frame may name them.
const streamedFrameBlobs = new Map<number, FigureFrameBlobStore>();
// Fill image pixels a display list refers to from those this page already received.
export function hydrateFigureImages(figure: FigureDisplayListResult): FigureDisplayListResult {
  return figureImagePayloads.hydrate(figure);
}
function dispatchPush(channel: string, payload: unknown): void {
  const handlers = pushHandlers.get(channel);
  if (handlers) {
    for (const handler of handlers) handler(payload);
  }
  for (const handler of anyPushHandlers) handler(channel, payload);
}
//=============================================================================
export interface LocalRpcBackend {
  handle(method: string, params: Record<string, unknown>, signal: AbortSignal): Promise<unknown>;
  dispose?(): void;
}
//=============================================================================
let localBackend: LocalRpcBackend | null = null;
// Route backend push into subscribers. Installed once, unconditionally, so the
// real backend can call it as soon as the page loads.
window.__nelsonPush = (channel: string, payloadJson: string) => {
  let payload: unknown = payloadJson;
  try {
    payload = JSON.parse(payloadJson);
  } catch {
    /* leave as raw string */
  }
  if (channel === 'figure.frame') {
    const frame = payload as { handle?: number; displayList?: FigureDisplayListResult };
    if (frame?.displayList) {
      dispatchFigureFrame(frame.handle, frame.displayList);
      return;
    }
  }
  if (channel === 'figure.closed') {
    const closed = payload as { handle?: number };
    if (typeof closed?.handle === 'number') streamedFrameBlobs.delete(closed.handle);
  }
  dispatchPush(channel, payload);
};
//=============================================================================
// A pushed figure frame, JSON or binary: fill its images from the cache, then publish it.
function dispatchFigureFrame(handle: number | undefined, frame: FigureDisplayListResult): void {
  const displayList = figureImagePayloads.hydrate(frame);
  if (figureImagePayloads.missingPayload(displayList)) {
    dispatchPush('figure.payloadMissing', { handle: handle ?? displayList.handle });
  }
  dispatchPush('figure.frame', { handle, displayList });
}
//=============================================================================
// Binary frames answering an RPC, held until the reply names them.
const RPC_FRAME_BACKLOG = 8;
const RPC_FRAME_WAIT_MS = 5000;
const rpcFrames = new Map<number, FigureDisplayListResult>();
const rpcFrameWaiters = new Map<number, (frame: FigureDisplayListResult) => void>();
window.__nelsonBin = (bytes: Uint8Array) => {
  const frame = decodeBinaryFigureFrame(bytes);
  if (!frame) return;
  if (frame.rpcFrameId === 0) {
    let store = streamedFrameBlobs.get(frame.handle);
    if (!store) {
      store = new Map();
      streamedFrameBlobs.set(frame.handle, store);
    }
    const resolved = resolveFigureFrameBlobs(frame.displayList, store);
    if (resolved.missing) {
      // The frame names a blob this page lacks: keep the picture and fetch the full list.
      dispatchPush('figure.payloadMissing', { handle: frame.handle });
    } else {
      dispatchFigureFrame(frame.handle, resolved.displayList);
    }
    acknowledgeFigureFrame(frame.handle, frame.sequence);
    return;
  }
  const waiter = rpcFrameWaiters.get(frame.rpcFrameId);
  if (waiter) {
    rpcFrameWaiters.delete(frame.rpcFrameId);
    waiter(frame.displayList);
    return;
  }
  rpcFrames.set(frame.rpcFrameId, frame.displayList);
  if (rpcFrames.size > RPC_FRAME_BACKLOG) {
    const oldest = rpcFrames.keys().next().value;
    if (oldest !== undefined) rpcFrames.delete(oldest);
  }
};
//=============================================================================
// Tells the engine a pushed frame was handled, once the page had a chance to paint it.
// The timer covers a hidden page, where animation frames do not fire.
function acknowledgeFigureFrame(handle: number, sequence: number): void {
  if (sequence === 0 || typeof window.webui?.call !== 'function') return;
  let sent = false;
  const send = () => {
    if (sent) return;
    sent = true;
    const envelope = JSON.stringify({
      id: nextId++,
      method: 'figure.frameAck',
      params: { handle, sequence },
    });
    window.webui?.call('rpc', envelope).catch(() => undefined);
  };
  window.requestAnimationFrame(send);
  window.setTimeout(send, 100);
}
//=============================================================================
function takeRpcFrame(id: number, signal: AbortSignal): Promise<FigureDisplayListResult> {
  const held = rpcFrames.get(id);
  if (held) {
    rpcFrames.delete(id);
    return Promise.resolve(held);
  }
  return new Promise((resolve, reject) => {
    const fail = (message: string) => {
      rpcFrameWaiters.delete(id);
      reject(new Error(message));
    };
    const timer = setTimeout(
      () => fail('nelson-gui: binary figure frame not received'),
      RPC_FRAME_WAIT_MS
    );
    signal.addEventListener('abort', () => {
      clearTimeout(timer);
      fail('nelson-gui: request aborted');
    });
    rpcFrameWaiters.set(id, (frame) => {
      clearTimeout(timer);
      resolve(frame);
    });
  });
}
//=============================================================================
// A binary frame the engine sent under an id of its own, images filled in.
export function takeFigureFrame(id: number): Promise<FigureDisplayListResult> {
  return takeRpcFrame(id, new AbortController().signal).then((frame) =>
    figureImagePayloads.hydrate(frame)
  );
}
//=============================================================================
// These requests return a figure frame; the real backend sends it as a binary frame.
const BINARY_FRAME_METHODS = new Set<string>([
  'figure.getDisplayList',
  'figure.setView',
  'figure.setSize',
]);
//=============================================================================
export function onPush(channel: string, cb: PushHandler): () => void {
  let set = pushHandlers.get(channel);
  if (!set) {
    set = new Set();
    pushHandlers.set(channel, set);
  }
  set.add(cb);
  return () => set!.delete(cb);
}
//=============================================================================
export function onAnyPush(cb: (channel: string, payload: unknown) => void): () => void {
  anyPushHandlers.add(cb);
  return () => anyPushHandlers.delete(cb);
}
//=============================================================================
// Emit a push locally (used by the mock backend).
export function emitLocalPush(channel: string, payload: unknown): void {
  window.__nelsonPush?.(channel, JSON.stringify(payload));
}
//=============================================================================
// Local backends already own structured values. High-frequency payloads such
// as animation display lists must not take an avoidable stringify/parse trip.
export function emitLocalPushValue(channel: string, payload: unknown): void {
  dispatchPush(channel, payload);
}
//=============================================================================
export function installLocalRpcBackend(backend: LocalRpcBackend): () => void {
  localBackend?.dispose?.();
  localBackend = backend;
  return () => {
    if (localBackend !== backend) return;
    localBackend = null;
    backend.dispose?.();
  };
}
//=============================================================================
let nextId = 1;
let mockEngine: import('./mockEngine').MockEngine | null = null;
async function getMockEngine(): Promise<import('./mockEngine').MockEngine> {
  if (!mockEngine) {
    const { MockEngine } = await import('./mockEngine');
    mockEngine = new MockEngine(emitLocalPush);
  }
  return mockEngine;
}
//=============================================================================
export const isBackendConnected = (): boolean =>
  typeof window.webui?.call === 'function' || localBackend !== null;
//=============================================================================
// webui.js creates window.webui on DOMContentLoaded, after the bundle ran: earlier calls reach the mock.
export function whenBridgeReady(): Promise<void> {
  if (isBackendConnected() || !document.querySelector('script[src*="webui.js"]')) {
    return Promise.resolve();
  }
  return new Promise((resolve) =>
    document.addEventListener('DOMContentLoaded', () => resolve(), { once: true })
  );
}
// WebUI opens its WebSocket a beat after the page loads, so early calls fail
// until it is up. The failure is not always the tidy "WebSocket is not
// connected": webui.js can also throw a TypeError while its internal state is
// half-built. Any transport-level throw is retried (up to ~10s) for calls the
// caller marked as safe to resend. Engine-side failures never come through here
// (they are returned as an {error} envelope, not thrown).
// The socket usually opens within milliseconds, so the first retries come
// quickly (10, 20, 40... ms) and later ones every 200 ms.
const retryDelayMs = (attempt: number): number => Math.min(200, 10 * 2 ** attempt);
async function callWithRetry(
  envelope: string,
  allowRetry: boolean,
  signal: AbortSignal
): Promise<string> {
  const maxAttempts = 50;
  for (let attempt = 0; ; attempt++) {
    try {
      return await window.webui!.call('rpc', envelope);
    } catch (e) {
      if (allowRetry && attempt < maxAttempts && !signal.aborted) {
        await abortableSleep(retryDelayMs(attempt), signal);
        continue;
      }
      throw e;
    }
  }
}
//=============================================================================
// Retrying resends the SAME envelope, so it must be limited to idempotent reads.
// Re-sending a side-effectful call (a callback, a command, a cell edit) would
// execute it again, e.g. a uicontrol click firing its Callback two or three times
// over a flaky cold connection. These methods are sent exactly once.
const NON_IDEMPOTENT_METHODS = new Set<string>([
  'figure.close',
  'uicontrol.action',
  'term.input',
  'shell.run',
  'var.setCell',
  'editor.save',
  'examples.open',
  'examples.run',
  'debugger.toggleBreakpoint',
  'debugger.setBreakpoint',
  'debugger.removeBreakpoint',
  'debugger.removeAllBreakpoints',
  'debugger.setAllEnabled',
  'debugger.moveBreakpoints',
  'debugger.setErrorBreakpoints',
  'debugger.command',
  'history.clear',
  'fs.chdir',
  'fs.dialog.native',
  'fs.dialog.accept',
  'fs.dialog.start',
  'profile.control',
  'profile.export',
  'assistant.prompt',
  'external.open',
]);
//=============================================================================
export function rpc<T = unknown>(
  method: string,
  params?: RpcParams,
  options?: RpcOptions
): Promise<T> {
  return withDeadline(`RPC ${method}`, (signal) => callRpc<T>(method, params, signal), options);
}
//=============================================================================
async function callRpc<T>(method: string, params: RpcParams, signal: AbortSignal): Promise<T> {
  const id = nextId++;
  const useWebUi = typeof window.webui?.call === 'function';
  const sentParams =
    useWebUi && BINARY_FRAME_METHODS.has(method) ? { ...(params ?? {}), binary: true } : params;
  const envelope = JSON.stringify({ id, method, params: sentParams ?? {} });

  if (useWebUi) {
    const raw = await callWithRetry(envelope, !NON_IDEMPOTENT_METHODS.has(method), signal);
    let parsed: { id?: number; result?: T; error?: { message: string } };
    try {
      parsed = JSON.parse(raw);
    } catch {
      throw new Error(`nelson-gui: malformed RPC response for "${method}"`);
    }
    if (parsed.error) throw new Error(`nelson-gui RPC "${method}": ${parsed.error.message}`);
    const binaryFrameId = (parsed.result as { binaryFrame?: number } | undefined)?.binaryFrame;
    if (typeof binaryFrameId === 'number') {
      return figureImagePayloads.hydrate(await takeRpcFrame(binaryFrameId, signal)) as T;
    }
    if (method.startsWith('figure.')) {
      const figure = parsed.result as FigureDisplayListResult | undefined;
      if (Array.isArray(figure?.primitives)) {
        return figureImagePayloads.hydrate(figure) as T;
      }
    }
    return parsed.result as T;
  }

  if (localBackend) {
    return (await localBackend.handle(
      method,
      (params ?? {}) as Record<string, unknown>,
      signal
    )) as T;
  }

  // Standalone dev: route to the in-process mock engine.
  const engine = await getMockEngine();
  return (await engine.handle(method, (params ?? {}) as Record<string, unknown>)) as T;
}
//=============================================================================
