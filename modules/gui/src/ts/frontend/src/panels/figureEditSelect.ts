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
import type { SelectionFrame } from '../rpc/types';
import { figureHistoryGroup } from './figureHistory';
//=============================================================================
// Plot edit mode: a click selects the object under the pointer, a box drawn over
// the figure selects the objects inside it; with Shift, the objects taken change
// state and the others keep theirs. Delete deletes the selection.
//=============================================================================
export type EditRequest =
  | { action: 'edit'; item: 'select'; x: number; y: number; extend: boolean }
  | { action: 'edit'; item: 'open'; x: number; y: number }
  | {
      action: 'edit';
      item: 'box';
      box: [number, number, number, number];
      // the points the drag went from and to: a drag from a chart moves it
      press: [number, number];
      release: [number, number];
      // the size of the figure the page draws, in the pixels of the boxes
      size: [number, number];
      extend: boolean;
    }
  | { action: 'edit'; item: 'delete' | 'copy' | 'cut' | 'paste' }
  | {
      action: 'edit';
      item: 'place';
      handle: number;
      // [left bottom width height] in figure pixels from the bottom left
      box: [number, number, number, number];
      from: [number, number, number, number];
      size: [number, number];
    }
  | { action: 'edit'; item: 'nudge'; dx: number; dy: number; size: [number, number] }
  | { action: 'edit'; item: 'grab'; x: number; y: number; size: [number, number] }
  | {
      action: 'edit';
      item: 'drag';
      press: [number, number];
      release: [number, number];
      size: [number, number];
      historyGroup: string;
      done?: boolean;
    };
//=============================================================================
// Below this drag size (px) a gesture is a click.
const MIN_BOX = 4;
//=============================================================================
interface Point {
  // fractions of the figure (0..1, from the top left)
  fx: number;
  fy: number;
}
//=============================================================================
// The engine request of a gesture, in figure pixels from the bottom left: a click
// at the release point, or the box [x0 x1 y0 y1].
export function editGestureRequest(
  from: Point,
  to: Point,
  width: number,
  height: number,
  extend: boolean
): EditRequest {
  const dx = Math.abs(to.fx - from.fx) * width;
  const dy = Math.abs(to.fy - from.fy) * height;
  if (dx < MIN_BOX && dy < MIN_BOX) {
    return { action: 'edit', item: 'select', x: to.fx * width, y: (1 - to.fy) * height, extend };
  }
  return {
    action: 'edit',
    item: 'box',
    box: [
      Math.min(from.fx, to.fx) * width,
      Math.max(from.fx, to.fx) * width,
      (1 - Math.max(from.fy, to.fy)) * height,
      (1 - Math.min(from.fy, to.fy)) * height,
    ],
    press: [from.fx * width, (1 - from.fy) * height],
    release: [to.fx * width, (1 - to.fy) * height],
    size: [width, height],
    extend,
  };
}
//=============================================================================
// A double click shows the properties of the object under it.
export function editOpenRequest(
  event: ReactMouseEvent,
  size: { width: number; height: number }
): EditRequest {
  // the page counts from the top, the figure from the bottom
  const [x, y] = figurePixelOf(event, size);
  return { action: 'edit', item: 'open', x, y: size.height - y };
}
//=============================================================================
// A chart of a 2-D axes the engine took under a press: each step of the drag moves it
// from where it was at the press, one request at a time, the latest step kept while one
// runs; the last step selects it and makes the whole drag one undo step.
export interface ChartDrag {
  move: (release: [number, number]) => void;
  finish: (release: [number, number]) => Promise<void>;
}
export function createChartDrag(
  press: [number, number],
  size: [number, number],
  action: (request: EditRequest) => Promise<unknown>
): ChartDrag {
  const historyGroup = figureHistoryGroup();
  let running: Promise<unknown> | null = null;
  let waiting: [number, number] | null = null;
  const send = (release: [number, number], done: boolean) =>
    action({
      action: 'edit',
      item: 'drag',
      press,
      release,
      size,
      historyGroup,
      ...(done ? { done } : {}),
    });
  const pump = () => {
    if (running || !waiting) return;
    const release = waiting;
    waiting = null;
    running = send(release, false)
      .catch(() => undefined)
      .finally(() => {
        running = null;
        pump();
      });
  };
  return {
    move: (release) => {
      waiting = release;
      pump();
    },
    finish: async (release) => {
      waiting = null;
      if (running) await running;
      await send(release, true);
    },
  };
}
//=============================================================================
interface EditOptions {
  width: number;
  height: number;
  action: (request: EditRequest) => Promise<unknown>;
  cancelDrag: { current: (() => void) | null };
}
//=============================================================================
export function startFigureEditSelect(event: ReactMouseEvent, options: EditOptions) {
  if (event.button !== 0) return;
  event.preventDefault();
  options.cancelDrag.current?.();
  const overlay = event.currentTarget as HTMLElement;
  const rect0 = overlay.getBoundingClientRect();
  if (rect0.width <= 0 || rect0.height <= 0) return;
  const extend = event.shiftKey;
  // fractions of the overlay, read fresh on every move: the stage may be scaled
  const frac = (clientX: number, clientY: number): Point => {
    const r = overlay.getBoundingClientRect();
    const clamp = (value: number) => Math.min(Math.max(value, 0), 1);
    return {
      fx: r.width > 0 ? clamp((clientX - r.left) / r.width) : 0,
      fy: r.height > 0 ? clamp((clientY - r.top) / r.height) : 0,
    };
  };
  const from = frac(event.clientX, event.clientY);
  let to = from;
  const pixels = (point: Point): [number, number] => [
    point.fx * options.width,
    (1 - point.fy) * options.height,
  ];
  const size: [number, number] = [options.width, options.height];
  // a press on a chart drags it live; elsewhere the box selects
  let chart: ChartDrag | null = null;
  let released = false;
  const dragged = () =>
    Math.abs(to.fx - from.fx) * options.width >= MIN_BOX ||
    Math.abs(to.fy - from.fy) * options.height >= MIN_BOX;
  const grabbed: Promise<ChartDrag | null> = extend
    ? Promise.resolve(null)
    : options
        .action({ action: 'edit', item: 'grab', x: pixels(from)[0], y: pixels(from)[1], size })
        .then((result) => {
          const handle = (result as { chart?: number | null } | undefined)?.chart;
          if (typeof handle !== 'number') return null;
          const taken = createChartDrag(pixels(from), size, options.action);
          if (released) return taken;
          chart = taken;
          band.remove();
          if (dragged()) chart.move(pixels(to));
          return chart;
        })
        .catch(() => null);
  const band = document.createElement('div');
  band.className = 'figure-panel__editband';
  const draw = () => {
    band.style.left = `${Math.min(from.fx, to.fx) * 100}%`;
    band.style.width = `${Math.abs(to.fx - from.fx) * 100}%`;
    band.style.top = `${Math.min(from.fy, to.fy) * 100}%`;
    band.style.height = `${Math.abs(to.fy - from.fy) * 100}%`;
  };
  const move = (next: MouseEvent) => {
    to = frac(next.clientX, next.clientY);
    if (chart) {
      if (dragged()) chart.move(pixels(to));
      return;
    }
    if (!band.parentElement) overlay.appendChild(band);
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
    released = true;
    detach();
    const request = editGestureRequest(from, to, options.width, options.height, extend);
    // a click selects at once, in order with a double click; a drag waits to know
    // whether it took a chart
    if (request.item !== 'box') {
      void options.action(request);
      return;
    }
    void grabbed.then((taken) => (taken ? taken.finish(pixels(to)) : options.action(request)));
  };
  window.addEventListener('mousemove', move);
  window.addEventListener('mouseup', up);
  window.addEventListener('blur', detach);
  options.cancelDrag.current = detach;
}
//=============================================================================
// Distance (px) from a handle at which a press takes the handle.
const GRIP_PIXELS = 5;
// Smallest size (px) a resize leaves.
const MIN_SIZE = 4;
// Where a press takes a selection frame: inside it moves the object, on one of its
// handles it resizes it (n, s, e, w and their corners).
export type FrameGrip = 'move' | 'n' | 's' | 'e' | 'w' | 'ne' | 'nw' | 'se' | 'sw';
export interface FrameHit {
  frame: SelectionFrame;
  grip: FrameGrip;
}
//=============================================================================
// An axes frame (eight handles, resizable) holds charts and texts: a press inside it
// is left to the engine, which moves the object under it, the chart or the axes.
export function frameHoldsObjects(frame: SelectionFrame): boolean {
  return frame.sides && frame.resizable;
}
//=============================================================================
// The frame and the grip under (x, y), in figure pixels from the top left; handles
// before insides, the last frame drawn first.
export function frameHitAt(
  frames: SelectionFrame[] | undefined,
  x: number,
  y: number
): FrameHit | null {
  const list = frames ?? [];
  for (let k = list.length - 1; k >= 0; k--) {
    const frame = list[k];
    if (!frame.resizable) continue;
    const [left, top, width, height] = frame.box;
    const columns: [number, string][] = [
      [left, 'w'],
      [left + width / 2, ''],
      [left + width, 'e'],
    ];
    const rows: [number, string][] = [
      [top, 'n'],
      [top + height / 2, ''],
      [top + height, 's'],
    ];
    for (const [cy, row] of rows) {
      for (const [cx, column] of columns) {
        const grip = row + column;
        if (!grip || (!frame.sides && (!row || !column))) continue;
        if (Math.abs(x - cx) <= GRIP_PIXELS && Math.abs(y - cy) <= GRIP_PIXELS)
          return { frame, grip: grip as FrameGrip };
      }
    }
  }
  for (let k = list.length - 1; k >= 0; k--) {
    const [left, top, width, height] = list[k].box;
    if (x >= left && x <= left + width && y >= top && y <= top + height)
      return { frame: list[k], grip: 'move' };
  }
  return null;
}
//=============================================================================
// The box [left top width height] a frame takes when its grip moves by (dx, dy)
// pixels, x to the right and y down.
export function draggedFrameBox(
  box: [number, number, number, number],
  grip: FrameGrip,
  dx: number,
  dy: number
): [number, number, number, number] {
  let [left, top, width, height] = box;
  if (grip === 'move') return [left + dx, top + dy, width, height];
  if (grip.includes('w')) {
    const moved = Math.min(dx, width - MIN_SIZE);
    left += moved;
    width -= moved;
  }
  if (grip.includes('e')) width = Math.max(MIN_SIZE, width + dx);
  if (grip.includes('n')) {
    const moved = Math.min(dy, height - MIN_SIZE);
    top += moved;
    height -= moved;
  }
  if (grip.includes('s')) height = Math.max(MIN_SIZE, height + dy);
  return [left, top, width, height];
}
//=============================================================================
// The point of a mouse event on the figure, in figure pixels from the top left: the
// stage may be scaled.
export function figurePixelOf(
  event: ReactMouseEvent,
  figure: { width: number; height: number }
): [number, number] {
  const r = (event.currentTarget as HTMLElement).getBoundingClientRect();
  return [
    r.width > 0 ? ((event.clientX - r.left) / r.width) * figure.width : 0,
    r.height > 0 ? ((event.clientY - r.top) / r.height) * figure.height : 0,
  ];
}
//=============================================================================
// The cursor over a grip.
export function frameGripCursor(grip: FrameGrip): string {
  if (grip === 'move') return 'move';
  if (grip === 'n' || grip === 's') return 'ns-resize';
  if (grip === 'e' || grip === 'w') return 'ew-resize';
  return grip === 'ne' || grip === 'sw' ? 'nesw-resize' : 'nwse-resize';
}
//=============================================================================
// The engine request that places the object of a frame at a box.
export function framePlaceRequest(
  frame: SelectionFrame,
  box: [number, number, number, number],
  width: number,
  height: number
): EditRequest {
  const bottomLeft = (b: [number, number, number, number]): [number, number, number, number] => [
    b[0],
    height - b[1] - b[3],
    b[2],
    b[3],
  ];
  return {
    action: 'edit',
    item: 'place',
    handle: frame.handle,
    box: bottomLeft(box),
    from: bottomLeft(frame.box),
    size: [width, height],
  };
}
//=============================================================================
// The move (dx, dy) in pixels, y up, an arrow key gives the selected objects.
export function nudgeOfKey(key: string): [number, number] | null {
  const moves: Record<string, [number, number]> = {
    ArrowLeft: [-1, 0],
    ArrowRight: [1, 0],
    ArrowUp: [0, 1],
    ArrowDown: [0, -1],
  };
  return moves[key] ?? null;
}
//=============================================================================
// The request a key asks for in plot edit mode: Delete deletes the selection, an
// arrow moves it a pixel, Ctrl+C, Ctrl+X and Ctrl+V copy, cut and paste, Ctrl+Z
// undoes, Ctrl+Y or Ctrl+Shift+Z redoes.
export function editKeyRequest(
  event: { key: string; ctrlKey: boolean; metaKey: boolean; shiftKey: boolean },
  size: [number, number]
): EditRequest | { action: 'undo' | 'redo' } | null {
  const key = event.key.toLowerCase();
  if (event.ctrlKey || event.metaKey) {
    if (key === 'z') return { action: event.shiftKey ? 'redo' : 'undo' };
    if (key === 'y') return { action: 'redo' };
    const clipboard: Record<string, 'copy' | 'cut' | 'paste'> = { c: 'copy', x: 'cut', v: 'paste' };
    return clipboard[key] ? { action: 'edit', item: clipboard[key] } : null;
  }
  if (event.key === 'Delete' || event.key === 'Backspace')
    return { action: 'edit', item: 'delete' };
  const nudge = nudgeOfKey(event.key);
  return nudge ? { action: 'edit', item: 'nudge', dx: nudge[0], dy: nudge[1], size } : null;
}
//=============================================================================
interface FrameDragOptions {
  hit: FrameHit;
  // a press inside a frame that does not move is a click that selects
  width: number;
  height: number;
  action: (request: EditRequest) => Promise<unknown>;
  cancelDrag: { current: (() => void) | null };
}
//=============================================================================
// Drags a selection frame: its outline follows the pointer, the release places the
// object; a press that does not move leaves it.
export function startFigureFrameDrag(event: ReactMouseEvent, options: FrameDragOptions) {
  if (event.button !== 0) return;
  event.preventDefault();
  options.cancelDrag.current?.();
  const overlay = event.currentTarget as HTMLElement;
  const { frame, grip } = options.hit;
  const startX = event.clientX;
  const startY = event.clientY;
  let box = frame.box;
  let moved = false;
  const outline = document.createElement('div');
  outline.className = 'figure-panel__editframe';
  // pixels of the figure per pixel of the screen: the stage may be scaled
  const scale = () => {
    const r = overlay.getBoundingClientRect();
    return [
      r.width > 0 ? options.width / r.width : 1,
      r.height > 0 ? options.height / r.height : 1,
    ];
  };
  const draw = () => {
    outline.style.left = `${(box[0] / options.width) * 100}%`;
    outline.style.top = `${(box[1] / options.height) * 100}%`;
    outline.style.width = `${(box[2] / options.width) * 100}%`;
    outline.style.height = `${(box[3] / options.height) * 100}%`;
  };
  const move = (next: MouseEvent) => {
    const [sx, sy] = scale();
    const dx = (next.clientX - startX) * sx;
    const dy = (next.clientY - startY) * sy;
    moved = moved || Math.hypot(dx, dy) >= 2;
    if (!moved) return;
    box = draggedFrameBox(frame.box, grip, dx, dy);
    if (!outline.parentElement) overlay.appendChild(outline);
    draw();
  };
  const detach = () => {
    window.removeEventListener('mousemove', move);
    window.removeEventListener('mouseup', up);
    window.removeEventListener('blur', detach);
    outline.remove();
    if (options.cancelDrag.current === detach) options.cancelDrag.current = null;
  };
  const r0 = overlay.getBoundingClientRect();
  const press = {
    fx: r0.width > 0 ? (startX - r0.left) / r0.width : 0,
    fy: r0.height > 0 ? (startY - r0.top) / r0.height : 0,
  };
  const up = () => {
    detach();
    if (moved) void options.action(framePlaceRequest(frame, box, options.width, options.height));
    else if (grip === 'move')
      void options.action(editGestureRequest(press, press, options.width, options.height, false));
  };
  window.addEventListener('mousemove', move);
  window.addEventListener('mouseup', up);
  window.addEventListener('blur', detach);
  options.cancelDrag.current = detach;
}
//=============================================================================
