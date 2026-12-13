//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, it, expect, vi, beforeEach } from 'vitest';
//=============================================================================
const rpc = vi.fn(async (..._args: unknown[]): Promise<unknown> => ({}));
const pushHandlers = new Map<string, Set<(payload: unknown) => void>>();
vi.mock('../../src/rpc/client', () => ({
  rpc: (...a: unknown[]) => rpc(...a),
  onPush: (channel: string, handler: (payload: unknown) => void) => {
    if (!pushHandlers.has(channel)) pushHandlers.set(channel, new Set());
    pushHandlers.get(channel)!.add(handler);
    return () => pushHandlers.get(channel)!.delete(handler);
  },
}));
function push(channel: string, payload: unknown) {
  for (const handler of pushHandlers.get(channel) ?? []) handler(payload);
}
import {
  markFiguresLive,
  isFigureLive,
  parseFigureHandles,
  closeLiveFigures,
  releaseFigure,
  forgetClosedFigures,
  onLiveFigureClosed,
  withoutFigureHandle,
} from '../../src/notebook/liveFigures';
import { runCell } from '../../src/notebook/kernel';
//=============================================================================
beforeEach(() => rpc.mockClear());
describe('Notebook live-figure registry', () => {
  it('parseFigureHandles tolerates missing or malformed input', () => {
    expect(parseFigureHandles(undefined)).toEqual([]);
    expect(parseFigureHandles('not json')).toEqual([]);
    expect(parseFigureHandles('[3, -1, 8]')).toEqual([3, -1, 8]);
  });

  it('marks handles live and ignores -1 / invalid placeholders', () => {
    markFiguresLive([10, -1, 11]);
    expect(isFigureLive(10)).toBe(true);
    expect(isFigureLive(11)).toBe(true);
    expect(isFigureLive(-1)).toBe(false);
    expect(isFigureLive(999)).toBe(false);
  });

  it('closeLiveFigures forgets live handles and asks the engine to close them', async () => {
    markFiguresLive([20, 21]);
    await closeLiveFigures([20, 21, -1, 999]);
    expect(rpc).toHaveBeenCalledWith('notebook.closeFigures', { handles: [20, 21] });
    expect(isFigureLive(20)).toBe(false);
    expect(isFigureLive(21)).toBe(false);
  });

  it('closeLiveFigures makes no engine call when nothing is live', async () => {
    await closeLiveFigures([-1, 12345]);
    expect(rpc).not.toHaveBeenCalled();
  });

  it('releaseFigure forgets the handle and hands it back to the desktop', async () => {
    markFiguresLive([30]);
    await releaseFigure(30);
    expect(rpc).toHaveBeenCalledWith('notebook.releaseFigure', { handle: 30 });
    expect(isFigureLive(30)).toBe(false);
  });
});
//=============================================================================
describe('Notebook figures destroyed by the engine', () => {
  it('forgetClosedFigures frees live handles and tells each listener once', () => {
    const closed: number[] = [];
    const off = onLiveFigureClosed((h) => closed.push(h));
    markFiguresLive([40, 41]);
    forgetClosedFigures([40, 999, 40]);
    expect(isFigureLive(40)).toBe(false);
    expect(isFigureLive(41)).toBe(true);
    expect(closed).toEqual([40]);
    off();
    forgetClosedFigures([41]);
    expect(closed).toEqual([40]);
  });

  it('a figure.closed push (close all at the console) frees a live figure', () => {
    const closed: number[] = [];
    const off = onLiveFigureClosed((h) => closed.push(h));
    markFiguresLive([0, 1]);
    push('figure.closed', { handle: 0 });
    push('figure.closed', { handle: 7 });
    expect(closed).toEqual([0]);
    expect(isFigureLive(0)).toBe(false);
    expect(isFigureLive(1)).toBe(true);
    off();
    // no notebook listens any more: the push subscription is gone
    expect(pushHandlers.get('figure.closed')?.size ?? 0).toBe(0);
    forgetClosedFigures([1]);
  });

  it('withoutFigureHandle turns the closed slot into a picture slot', () => {
    expect(withoutFigureHandle('[0, 1, -1]', 1)).toBe('[0,-1,-1]');
    expect(withoutFigureHandle('[0, 1]', 5)).toBeNull();
    expect(withoutFigureHandle(undefined, 0)).toBeNull();
  });

  it('runCell frees the figures a run closed before the ones it created take their numbers', async () => {
    const order: string[] = [];
    const off = onLiveFigureClosed((h) => order.push(`closed ${h}`));
    markFiguresLive([50]);
    rpc.mockImplementationOnce(async () => ({
      ok: true,
      output: '',
      figures: [{ handle: 50, image: 'data:', width: 0, height: 0, interactive: true }],
      closedFigures: [50],
    }));
    const result = await runCell("close('all'); plot(1:3)", [], { resetLiveFigures: false });
    order.push('reply');
    // the new figure has the closed number: the page marks it live after the closure
    markFiguresLive(result.figures.map((f) => f.handle));
    expect(order).toEqual(['closed 50', 'reply']);
    expect(isFigureLive(50)).toBe(true);
    off();
    forgetClosedFigures([50]);
  });
});
//=============================================================================
