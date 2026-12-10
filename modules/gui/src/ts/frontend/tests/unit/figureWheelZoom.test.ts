//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { createFigureWheelZoom } from '../../src/panels/figureWheelZoom';
import { FOLLOW_INTERVAL_MS } from '../../src/panels/figureNavigationSession';
import { isEngineBusy } from '../../src/desktop/engineSession';
import type { RotatableAxes } from '../../src/rpc/types';
//=============================================================================
vi.mock('../../src/desktop/engineSession', () => ({ isEngineBusy: vi.fn(() => false) }));
let frames: Map<number, FrameRequestCallback>, dispose: () => void;
beforeEach(() => {
  vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'performance'] });
  frames = new Map();
  let id = 0;
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
    frames.set(++id, callback);
    return id;
  });
  vi.stubGlobal('cancelAnimationFrame', (id: number) => frames.delete(id));
  vi.mocked(isEngineBusy).mockReturnValue(false);
});
//=============================================================================
afterEach(() => {
  dispose?.();
  vi.unstubAllGlobals();
  vi.useRealTimers();
});
//=============================================================================
function setup(axesState: Partial<RotatableAxes> = {}, zoomMode = false) {
  const stage = document.createElement('div'),
    canvas = document.createElement('canvas');
  stage.append(canvas);
  stage.getBoundingClientRect = () => ({ left: 0, top: 0, width: 1000, height: 500 } as DOMRect);
  const completions: (() => void)[] = [];
  const action = vi.fn(
    (_request: Record<string, unknown>) => new Promise<void>((resolve) => completions.push(resolve))
  );
  const zoom = createFigureWheelZoom({
    stage,
    axes: () =>
      [{ handle: 22, rect: [0.5, 0, 0.5, 1], view: [-37.5, 30], ...axesState }] as RotatableAxes[],
    selectAxes: vi.fn(),
    action,
    zoomMode: () => zoomMode,
  });
  stage.addEventListener('wheel', zoom.wheel);
  dispose = () => {
    zoom.dispose();
    stage.removeEventListener('wheel', zoom.wheel);
  };
  const wheel = (deltaY: number, options: WheelEventInit = {}, target: Element = canvas) => {
    const event = new WheelEvent('wheel', {
      deltaY,
      clientX: 700,
      clientY: 200,
      bubbles: true,
      cancelable: true,
      ...options,
    });
    target.dispatchEvent(event);
    return event;
  };
  return { wheel, action, zoom, stage, completions };
}
//=============================================================================
function paint() {
  const callbacks = [...frames.values()];
  frames.clear();
  callbacks.forEach((f) => f(0));
}
//=============================================================================
async function complete(resolve: () => void) {
  resolve();
  await Promise.resolve();
  await Promise.resolve();
}
//=============================================================================
it('zooms the pointed subplot and merges wheel movement behind one running action', async () => {
  const { wheel, action, completions } = setup();
  expect(wheel(-100).defaultPrevented).toBe(true);
  paint();
  expect(action.mock.calls[0][0]).toMatchObject({ action: 'zoom', axesHandle: 22 });
  expect(action.mock.calls[0][0].factor).toBeCloseTo(Math.exp(0.2), 12);
  expect(action.mock.calls[0][0].focusXFrac).toBeCloseTo(0.4, 12);
  expect(action.mock.calls[0][0].focusYFrac).toBeCloseTo(0.4, 12);
  for (let i = 0; i < 30; i++) {
    wheel(1);
    paint();
  }
  expect(action).toHaveBeenCalledTimes(1);
  await complete(completions[0]);
  vi.advanceTimersByTime(FOLLOW_INTERVAL_MS);
  expect(action).toHaveBeenCalledTimes(2);
  expect(action.mock.calls[1][0].factor).toBeCloseTo(Math.exp(-0.06), 12);
});
//=============================================================================
it('flushes remaining zoom before a subsequent Fit and cancels it on disposal', () => {
  const { wheel, action, zoom } = setup();
  wheel(-10);
  paint();
  wheel(-20);
  zoom.flush();
  void action({ action: 'fit' });
  expect(action.mock.calls.map(([r]) => r.action)).toEqual(['zoom', 'zoom', 'fit']);
  wheel(100);
  zoom.dispose();
  paint();
  expect(action).toHaveBeenCalledTimes(3);
});
//=============================================================================
it('leaves the wheel alone when the axes interaction options turn zoom off', () => {
  const { wheel, action } = setup({ zoom: false });
  expect(wheel(-100).defaultPrevented).toBe(false);
  paint();
  expect(action).not.toHaveBeenCalled();
});
//=============================================================================
it('zooms an axes with its default interactions off only in zoom mode', () => {
  const off = setup({ interactive: false });
  expect(off.wheel(-100).defaultPrevented).toBe(false);
  dispose();
  const mode = setup({ interactive: false }, true);
  expect(mode.wheel(-100).defaultPrevented).toBe(true);
  paint();
  expect(mode.action).toHaveBeenCalledTimes(1);
  dispose();
  const unsupported = setup({ zoom: false }, true);
  expect(unsupported.wheel(-100).defaultPrevented).toBe(false);
});
//=============================================================================
it('keeps form scrolling, modified wheel events and plot margins untouched', () => {
  const { wheel, action, stage } = setup();
  const input = document.createElement('input');
  stage.append(input);
  expect(wheel(100, {}, input).defaultPrevented).toBe(false);
  expect(wheel(100, { altKey: true }).defaultPrevented).toBe(false);
  expect(wheel(100, { ctrlKey: true, metaKey: true }).defaultPrevented).toBe(false);
  expect(wheel(100, { clientX: 100 }).defaultPrevented).toBe(false);
  paint();
  expect(action).not.toHaveBeenCalled();
});
//=============================================================================
it('zooms the figure on a trackpad pinch, its default prevented by the page lock', () => {
  const { action, stage } = setup();
  // the page zoom lock prevents the default of the event before it reaches the figure
  const pinch = new WheelEvent('wheel', {
    deltaY: -10,
    ctrlKey: true,
    clientX: 700,
    clientY: 200,
    bubbles: true,
    cancelable: true,
  });
  pinch.preventDefault();
  stage.querySelector('canvas')!.dispatchEvent(pinch);
  paint();
  expect(action).toHaveBeenCalledTimes(1);
  // a pinch step counts five times a wheel pixel
  expect(action.mock.calls[0][0].factor).toBeCloseTo(Math.exp(0.1), 12);
});
//=============================================================================
it('normalizes line deltas and queues one zoom after a busy-engine wheel burst', () => {
  vi.mocked(isEngineBusy).mockReturnValue(true);
  const { wheel, action } = setup();
  for (let i = 0; i < 3; i++) {
    wheel(-1, { deltaMode: 1 });
    paint();
    vi.advanceTimersByTime(30);
  }
  expect(action).not.toHaveBeenCalled();
  // A quiet moment ends the wheel gesture: its state is queued even while busy.
  vi.advanceTimersByTime(180);
  expect(action).toHaveBeenCalledTimes(1);
  expect(action.mock.calls[0][0].factor).toBeCloseTo(Math.exp(48 * 0.002), 12);
});
//=============================================================================
