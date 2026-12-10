//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { MouseEvent as ReactMouseEvent } from 'react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { axesZoomAllowed } from '../../src/panels/figureAxes';
import { startFigureZoomRegion } from '../../src/panels/figureZoomRegion';
import type { FigureDisplayListResult } from '../../src/rpc/types';
//=============================================================================
let cancelDrag: { current: (() => void) | null };
beforeEach(() => {
  cancelDrag = { current: null };
});
//=============================================================================
afterEach(() => {
  cancelDrag.current?.();
});
//=============================================================================
function start(
  options: {
    is3d?: boolean;
    shiftKey?: boolean;
    direction?: 'in' | 'out';
    mixed?: boolean;
    axis?: Record<string, unknown>;
    hooks?: boolean;
    filtered?: boolean;
  } = {}
) {
  const overlay = document.createElement('div');
  overlay.getBoundingClientRect = () => ({ left: 0, top: 0, width: 1000, height: 600 } as DOMRect);
  document.body.appendChild(overlay);
  const action = vi.fn((request: Record<string, unknown>) =>
    Promise.resolve(request.action === 'modestart' ? { filtered: !!options.filtered } : null)
  );
  const selectAxes = vi.fn();
  const dl = {
    is3d: !!options.is3d || !!options.mixed,
    rotatableAxes: [
      { handle: 7, rect: [0.5, 0, 0.5, 1], view: [0, 90], is3d: !!options.is3d, ...options.axis },
    ],
    interactionMode: options.direction
      ? {
          mode: 'zoom',
          direction: options.direction,
          zoomMotion: 'both',
          panMotion: 'both',
          hooks: options.hooks,
        }
      : undefined,
  } as FigureDisplayListResult;
  startFigureZoomRegion(
    {
      button: 0,
      clientX: 600,
      clientY: 150,
      shiftKey: !!options.shiftKey,
      currentTarget: overlay,
      preventDefault: () => undefined,
    } as unknown as ReactMouseEvent,
    { dl, axesHandle: 0, selectAxes, action, cancelDrag }
  );
  return { overlay, action, selectAxes };
}
//=============================================================================
const move = (x: number, y: number) =>
  window.dispatchEvent(new MouseEvent('mousemove', { clientX: x, clientY: y }));
const up = (x: number, y: number) =>
  window.dispatchEvent(new MouseEvent('mouseup', { clientX: x, clientY: y }));
it('maps a rubber-band box to axes-relative fractions', () => {
  const { overlay, action, selectAxes } = start();
  expect(selectAxes).toHaveBeenCalledWith(7);
  expect(overlay.querySelector('.figure-panel__zoomband')).not.toBeNull();
  move(850, 450);
  up(850, 450);
  expect(action).toHaveBeenCalledTimes(1);
  const request = action.mock.calls[0][0] as Record<string, number[]>;
  expect(request.action).toBe('zoom');
  expect(request.axesHandle).toBe(7);
  expect((request.regionXFrac as number[])[0]).toBeCloseTo(0.2, 12);
  expect((request.regionXFrac as number[])[1]).toBeCloseTo(0.7, 12);
  expect((request.regionYFrac as number[])[0]).toBeCloseTo(0.25, 12);
  expect((request.regionYFrac as number[])[1]).toBeCloseTo(0.75, 12);
  expect(overlay.querySelector('.figure-panel__zoomband')).toBeNull();
});
//=============================================================================
it('treats a click as a point zoom-in anchored under the cursor', () => {
  const { action } = start();
  up(601, 151);
  expect(action).toHaveBeenCalledTimes(1);
  const request = action.mock.calls[0][0] as Record<string, number>;
  expect(request.factor).toBe(2);
  expect(request.regionXFrac).toBeUndefined();
  expect(request.focusXFrac).toBeCloseTo(0.202, 2);
});
//=============================================================================
it('zooms out on a Shift-click', () => {
  const { action } = start({ shiftKey: true });
  up(600, 150);
  expect((action.mock.calls[0][0] as Record<string, number>).factor).toBe(0.5);
});
//=============================================================================
it('never sends a region for a 3D axes, only a point zoom factor', () => {
  const { action } = start({ is3d: true });
  move(850, 450);
  up(850, 450);
  const request = action.mock.calls[0][0] as Record<string, unknown>;
  expect(request.regionXFrac).toBeUndefined();
  expect(request.factor).toBe(2);
});
//=============================================================================
it('zooms into a box on a 2D axes of a figure that also holds a 3D one', () => {
  const { action } = start({ mixed: true });
  move(850, 450);
  up(850, 450);
  const request = action.mock.calls[0][0] as Record<string, number[]>;
  expect((request.regionXFrac as number[])[0]).toBeCloseTo(0.2, 12);
});
//=============================================================================
it('zooms out on a click in zoom out mode and in on a Shift-click', () => {
  const out = start({ direction: 'out' });
  up(600, 150);
  expect((out.action.mock.calls[0][0] as Record<string, number>).factor).toBe(0.5);
  const back = start({ direction: 'out', shiftKey: true });
  up(600, 150);
  expect((back.action.mock.calls[0][0] as Record<string, number>).factor).toBe(2);
});
//=============================================================================
it('keeps a dragged box a point zoom out in zoom out mode', () => {
  const { action } = start({ direction: 'out' });
  move(850, 450);
  up(850, 450);
  const request = action.mock.calls[0][0] as Record<string, unknown>;
  expect(request.regionXFrac).toBeUndefined();
  expect(request.factor).toBe(0.5);
});
//=============================================================================
//=============================================================================
it('leaves an axes kept out of the zoom mode as it is', () => {
  const { overlay, action, selectAxes } = start({ axis: { modeAllowed: false } });
  expect(selectAxes).not.toHaveBeenCalled();
  expect(overlay.querySelector('.figure-panel__zoomband')).toBeNull();
  up(850, 450);
  expect(action).not.toHaveBeenCalled();
  expect(
    axesZoomAllowed({ handle: 7, rect: [0, 0, 1, 1], view: [0, 90], modeAllowed: false }, true)
  ).toBe(false);
  expect(axesZoomAllowed({ handle: 7, rect: [0, 0, 1, 1], view: [0, 90] }, true)).toBe(true);
});
//=============================================================================
it('draws a horizontal zoom band across the whole height of the axes', () => {
  const { overlay, action } = start({ axis: { navigation: { dimensions: 'x' } } });
  move(850, 152);
  const band = overlay.querySelector('.figure-panel__zoomband') as HTMLElement;
  expect(band.style.top).toBe('0%');
  expect(band.style.height).toBe('100%');
  expect(parseFloat(band.style.left)).toBeCloseTo(60, 6);
  expect(parseFloat(band.style.width)).toBeCloseTo(25, 6);
  // a drag along x only is a box, not a click
  up(850, 152);
  const request = action.mock.calls[0][0] as Record<string, number[]>;
  expect(request.regionXFrac[0]).toBeCloseTo(0.2, 12);
  expect(request.regionXFrac[1]).toBeCloseTo(0.7, 12);
  expect(request.factor).toBeUndefined();
});
//=============================================================================
it('reports the start and the end of a gesture of a zoom mode with hooks', async () => {
  const { action } = start({ direction: 'in', hooks: true });
  move(850, 450);
  up(850, 450);
  await Promise.resolve();
  expect(action.mock.calls.map(([request]) => request.action)).toEqual([
    'modestart',
    'zoom',
    'modeend',
  ]);
  expect(action.mock.calls[0][0]).toEqual({
    action: 'modestart',
    mode: 'zoom',
    axesHandle: 7,
    xFrac: 0.6,
    yFrac: 0.25,
  });
});
//=============================================================================
it('drops the gesture whose press the ButtonDownFilter takes', async () => {
  const { overlay, action } = start({ direction: 'in', hooks: true, filtered: true });
  await Promise.resolve();
  await Promise.resolve();
  expect(overlay.querySelector('.figure-panel__zoomband')).toBeNull();
  up(850, 450);
  expect(action.mock.calls.map(([request]) => request.action)).toEqual(['modestart', 'modeend']);
});
//=============================================================================
it('reports nothing without hooks or outside the zoom mode', () => {
  const { action } = start({ direction: 'in' });
  up(850, 450);
  expect(action.mock.calls.map(([request]) => request.action)).toEqual(['zoom']);
});
