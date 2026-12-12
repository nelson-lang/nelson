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
import { figureOverlayOf } from './figureOverlay';
import type { FigureDisplayListResult, MenuNode } from '../rpc/types';
import { pickRotatableAxes } from './figureAxes';
//=============================================================================
// Brushing: a box drawn over an axes marks the points of its charts inside it, a
// click marks the point under the pointer; with Shift, the points it covers change
// state (the brushed ones leave the brush).
// The menu of the brush tool edits the brushed data.
//=============================================================================
export type BrushRequest =
  | {
      action: 'brush';
      mode: 'region';
      axesHandle: number;
      regionXFrac: [number, number];
      regionYFrac: [number, number];
      // the box in figure pixels from the bottom left [x0 x1 y0 y1], for a 3-D view
      regionPx: [number, number, number, number];
      extend: boolean;
      pressX: number;
      pressY: number;
    }
  | {
      action: 'brush';
      mode: 'point';
      axesHandle: number;
      x: number;
      y: number;
      extend: boolean;
      pressX: number;
      pressY: number;
    }
  | { action: 'brush'; mode: 'clear' | 'remove' | 'removeunbrushed' | 'nan' | 'export' }
  // the brushed points as text for the clipboard
  | { action: 'brushcopy' };
//=============================================================================
// Below this drag size (px) a brush gesture is a click on a point.
const MIN_BOX = 4;
//=============================================================================
interface BrushGesture {
  // start and end of the gesture, in fractions of the figure (0..1, from the top left)
  from: { fx: number; fy: number };
  to: { fx: number; fy: number };
  // the axes rectangle in the same fractions: left, top, width, height
  axesRect: [number, number, number, number];
  axesHandle: number;
  // the figure size in pixels
  width: number;
  height: number;
  extend: boolean;
}
//=============================================================================
// The engine request of a brush gesture: a box in fractions of the axes rectangle,
// or a click in figure pixels from the bottom-left corner, as a pick reads them. The
// press point, in the same pixels, is where the ButtonDownFilter of the brush looks.
export function brushGestureRequest(gesture: BrushGesture): BrushRequest {
  const { from, to, axesRect, axesHandle, width, height, extend } = gesture;
  const pressX = from.fx * width;
  const pressY = (1 - from.fy) * height;
  const [left, top, axWidth, axHeight] = axesRect;
  const small =
    Math.abs(to.fx - from.fx) * width < MIN_BOX && Math.abs(to.fy - from.fy) * height < MIN_BOX;
  if (small || axWidth <= 0 || axHeight <= 0) {
    return {
      action: 'brush',
      mode: 'point',
      axesHandle,
      x: to.fx * width,
      y: (1 - to.fy) * height,
      extend,
      pressX,
      pressY,
    };
  }
  const clamp = (value: number) => Math.min(Math.max(value, 0), 1);
  const axX = (f: number) => clamp((f - left) / axWidth);
  const axY = (f: number) => clamp((f - top) / axHeight);
  return {
    action: 'brush',
    mode: 'region',
    axesHandle,
    regionXFrac: [axX(Math.min(from.fx, to.fx)), axX(Math.max(from.fx, to.fx))],
    regionYFrac: [axY(Math.min(from.fy, to.fy)), axY(Math.max(from.fy, to.fy))],
    regionPx: [
      Math.min(from.fx, to.fx) * width,
      Math.max(from.fx, to.fx) * width,
      (1 - Math.max(from.fy, to.fy)) * height,
      (1 - Math.min(from.fy, to.fy)) * height,
    ],
    extend,
    pressX,
    pressY,
  };
}
//=============================================================================
interface BrushOptions {
  dl: FigureDisplayListResult;
  axesHandle: number;
  selectAxes: (handle: number) => void;
  action: (request: BrushRequest) => Promise<unknown>;
  cancelDrag: { current: (() => void) | null };
}
//=============================================================================
export function startFigureBrushRegion(event: ReactMouseEvent, options: BrushOptions) {
  if (event.button !== 0) return;
  event.preventDefault();
  options.cancelDrag.current?.();
  const overlay = event.currentTarget as HTMLElement;
  const rect0 = overlay.getBoundingClientRect();
  if (rect0.width <= 0 || rect0.height <= 0) return;
  const picked = pickRotatableAxes(options.dl.rotatableAxes, rect0, event.clientX, event.clientY);
  // BrushSupported 'off': the brush does nothing on that axes
  if (picked?.brush === false) return;
  const axesHandle = picked?.handle ?? options.axesHandle;
  const axesRect: [number, number, number, number] = picked?.rect ?? [0, 0, 1, 1];
  if (axesHandle) options.selectAxes(axesHandle);
  const extend = event.shiftKey;
  // fractions of the overlay, read fresh on every move: the stage may be scaled
  const frac = (clientX: number, clientY: number) => {
    const r = overlay.getBoundingClientRect();
    return {
      fx: r.width > 0 ? (clientX - r.left) / r.width : 0,
      fy: r.height > 0 ? (clientY - r.top) / r.height : 0,
    };
  };
  const from = frac(event.clientX, event.clientY);
  let to = from;
  const band = document.createElement('div');
  band.className = 'figure-panel__brushband';
  figureOverlayOf(overlay).appendChild(band);
  const [left, top, axWidth, axHeight] = axesRect;
  const clampX = (f: number) => Math.min(Math.max(f, left), left + axWidth);
  const clampY = (f: number) => Math.min(Math.max(f, top), top + axHeight);
  const draw = () => {
    const x0 = clampX(Math.min(from.fx, to.fx));
    const x1 = clampX(Math.max(from.fx, to.fx));
    const y0 = clampY(Math.min(from.fy, to.fy));
    const y1 = clampY(Math.max(from.fy, to.fy));
    band.style.left = `${x0 * 100}%`;
    band.style.width = `${Math.max(0, x1 - x0) * 100}%`;
    band.style.top = `${y0 * 100}%`;
    band.style.height = `${Math.max(0, y1 - y0) * 100}%`;
  };
  draw();
  const move = (next: MouseEvent) => {
    to = frac(next.clientX, next.clientY);
    draw();
  };
  const detach = () => {
    window.removeEventListener('mousemove', move);
    window.removeEventListener('mouseup', up);
    window.removeEventListener('blur', detach);
    band.remove();
    if (options.cancelDrag.current === detach) options.cancelDrag.current = null;
  };
  const up = (next: MouseEvent) => {
    to = frac(next.clientX, next.clientY);
    detach();
    void options.action(
      brushGestureRequest({
        from,
        to,
        axesRect,
        axesHandle,
        width: options.dl.width,
        height: options.dl.height,
        extend,
      })
    );
  };
  window.addEventListener('mousemove', move);
  window.addEventListener('mouseup', up);
  window.addEventListener('blur', detach);
  options.cancelDrag.current = detach;
}
//=============================================================================
const BRUSH_MENU_MODES = ['remove', 'removeunbrushed', 'nan', 'clear', 'export', 'copy'] as const;
// The menu of the brush tool, one entry per edit of the brushed data.
export function brushMenuItems(label: (key: string) => string): MenuNode[] {
  const texts = [
    'Remove',
    'Remove Unbrushed',
    'Replace with NaNs',
    'Clear all brushing',
    'Create Variable',
    'Copy to clipboard',
  ];
  return BRUSH_MENU_MODES.map((_, k) => ({ handle: k + 1, text: label(texts[k]) }));
}
// The engine request of an entry of that menu.
export function brushMenuRequest(item: number): BrushRequest | null {
  const mode = BRUSH_MENU_MODES[item - 1];
  if (mode === 'copy') return { action: 'brushcopy' };
  return mode ? { action: 'brush', mode } : null;
}
//=============================================================================
// The text the engine answered a copy of the brushed points with: written to the
// clipboard, which keeps what it held when nothing is brushed.
export function copyBrushedText(
  result: unknown,
  clipboard: Pick<Clipboard, 'writeText'> | undefined
) {
  const text = (result as { clipboard?: unknown } | undefined)?.clipboard;
  if (typeof text !== 'string' || text === '' || !clipboard) return false;
  void clipboard.writeText(text).catch(() => undefined);
  return true;
}
//=============================================================================
