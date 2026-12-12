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
import {
  brushGestureRequest,
  brushMenuItems,
  brushMenuRequest,
  copyBrushedText,
  startFigureBrushRegion,
} from '../../src/panels/figureBrushRegion';
import { figureShortcut } from '../../src/panels/figureShortcuts';
import type { FigureDisplayListResult } from '../../src/rpc/types';
//=============================================================================
let cancelDrag: { current: (() => void) | null };
beforeEach(() => {
  cancelDrag = { current: null };
});
afterEach(() => {
  cancelDrag.current?.();
});
//=============================================================================
function start(shiftKey = false, brush?: boolean) {
  const overlay = document.createElement('div');
  overlay.getBoundingClientRect = () => ({ left: 0, top: 0, width: 1000, height: 600 } as DOMRect);
  document.body.appendChild(overlay);
  const action = vi.fn((_request: unknown) => Promise.resolve());
  const selectAxes = vi.fn();
  const dl = {
    width: 1000,
    height: 600,
    rotatableAxes: [{ handle: 7, rect: [0.5, 0, 0.5, 1], view: [0, 90], brush }],
  } as unknown as FigureDisplayListResult;
  startFigureBrushRegion(
    {
      button: 0,
      clientX: 600,
      clientY: 150,
      shiftKey,
      currentTarget: overlay,
      preventDefault: () => undefined,
    } as unknown as ReactMouseEvent,
    { dl, axesHandle: 0, selectAxes, action, cancelDrag }
  );
  return { overlay, action, selectAxes };
}
const move = (x: number, y: number) =>
  window.dispatchEvent(new MouseEvent('mousemove', { clientX: x, clientY: y }));
const up = (x: number, y: number) =>
  window.dispatchEvent(new MouseEvent('mouseup', { clientX: x, clientY: y }));
//=============================================================================
it('brushes the box drawn over an axes, in fractions of the axes rectangle', () => {
  const { overlay, action, selectAxes } = start();
  expect(selectAxes).toHaveBeenCalledWith(7);
  expect(overlay.querySelector('.figure-panel__brushband')).not.toBeNull();
  move(850, 450);
  up(850, 450);
  expect(overlay.querySelector('.figure-panel__brushband')).toBeNull();
  expect(action).toHaveBeenCalledTimes(1);
  const request = action.mock.calls[0][0] as {
    mode: string;
    axesHandle: number;
    regionXFrac: number[];
    regionYFrac: number[];
    extend: boolean;
  };
  expect(request.mode).toBe('region');
  expect(request.axesHandle).toBe(7);
  expect(request.regionXFrac[0]).toBeCloseTo(0.2, 12);
  expect(request.regionXFrac[1]).toBeCloseTo(0.7, 12);
  expect(request.regionYFrac[0]).toBeCloseTo(0.25, 12);
  expect(request.regionYFrac[1]).toBeCloseTo(0.75, 12);
  expect(request.extend).toBe(false);
});
//=============================================================================
it('does not brush an axes whose BrushSupported option is off', () => {
  const { overlay, action, selectAxes } = start(false, false);
  expect(overlay.querySelector('.figure-panel__brushband')).toBeNull();
  move(850, 450);
  up(850, 450);
  expect(action).not.toHaveBeenCalled();
  expect(selectAxes).not.toHaveBeenCalled();
});
//=============================================================================
it('brushes the point under a click, in figure pixels from the bottom left', () => {
  const { action } = start(true);
  up(602, 151);
  expect(action.mock.calls[0][0]).toEqual({
    action: 'brush',
    mode: 'point',
    axesHandle: 7,
    x: 602,
    y: 449,
    extend: true,
    pressX: 600,
    pressY: 450,
  });
});
//=============================================================================
it('keeps the box inside the axes rectangle', () => {
  const request = brushGestureRequest({
    from: { fx: 0.4, fy: -0.2 },
    to: { fx: 0.75, fy: 0.5 },
    axesRect: [0.5, 0, 0.5, 1],
    axesHandle: 3,
    width: 800,
    height: 600,
    extend: false,
  });
  expect(request).toEqual({
    action: 'brush',
    mode: 'region',
    axesHandle: 3,
    regionXFrac: [0, 0.5],
    regionYFrac: [0, 0.5],
    // unclamped, for a 3-D view: the points drawn inside the box
    regionPx: [320, 600, 300, 720],
    extend: false,
    pressX: 320,
    pressY: 720,
  });
});
//=============================================================================
it('lists the edits of the brushed data and maps them to engine requests', () => {
  const items = brushMenuItems((key) => key);
  expect(items.map((item) => item.text)).toEqual([
    'Remove',
    'Remove Unbrushed',
    'Replace with NaNs',
    'Clear all brushing',
    'Create Variable',
    'Copy to clipboard',
  ]);
  expect(items.map((item) => brushMenuRequest(item.handle))).toEqual([
    { action: 'brush', mode: 'remove' },
    { action: 'brush', mode: 'removeunbrushed' },
    { action: 'brush', mode: 'nan' },
    { action: 'brush', mode: 'clear' },
    { action: 'brush', mode: 'export' },
    { action: 'brushcopy' },
  ]);
  expect(brushMenuRequest(99)).toBeNull();
});
//=============================================================================
it('writes the brushed points the engine answered to the clipboard', () => {
  const written: string[] = [];
  const clipboard = { writeText: (text: string) => (written.push(text), Promise.resolve()) };
  expect(copyBrushedText({ clipboard: '2\t20\n3\t30' }, clipboard)).toBe(true);
  expect(written).toEqual(['2\t20\n3\t30']);
  // nothing brushed: the clipboard keeps what it holds
  expect(copyBrushedText({ clipboard: '' }, clipboard)).toBe(false);
  expect(copyBrushedText({}, clipboard)).toBe(false);
  expect(copyBrushedText({ clipboard: 'x' }, undefined)).toBe(false);
  expect(written).toHaveLength(1);
});
//=============================================================================
it('selects the brush tool with the B key', () => {
  const key = {
    key: 'b',
    ctrlKey: false,
    altKey: false,
    metaKey: false,
    repeat: false,
    isComposing: false,
  };
  expect(figureShortcut(key, false)).toBe('brush');
});
//=============================================================================
