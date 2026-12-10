//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Moving and resizing the annotations of a figure with the pointer. Positions are
// [x y w h] in figure fractions from the bottom left corner; a line goes from
// (x, y) to (x + w, y + h).
//=============================================================================
export interface FigureAnnotationShape {
  handle: number;
  kind: 'line' | 'box';
  position: [number, number, number, number];
  // the box of the text of a text arrow, as it is drawn: the text moves the arrow
  textBox?: [number, number, number, number];
  // Selected 'on': the shape shows its selection handles
  selected?: boolean;
}
// move: the whole shape; start and end: the ends of a line; sw, se, nw, ne: the
// corners of a box; s, n, w, e: the middles of its sides
export type AnnotationGrip =
  | 'move'
  | 'start'
  | 'end'
  | 'sw'
  | 'se'
  | 'nw'
  | 'ne'
  | 's'
  | 'n'
  | 'w'
  | 'e';
export interface AnnotationHit {
  shape: FigureAnnotationShape;
  grip: AnnotationGrip;
}
//=============================================================================
// How close to a grip, or to a line, the pointer takes it, in pixels.
const GRIP_PIXELS = 7;
const LINE_PIXELS = 6;
//=============================================================================
// The annotation under a point of the stage (pixels from its top left corner),
// the one drawn last first.
export function annotationAt(
  shapes: FigureAnnotationShape[] | undefined,
  width: number,
  height: number,
  px: number,
  py: number
): AnnotationHit | null {
  if (!shapes || width <= 0 || height <= 0) return null;
  const toPixels = (fx: number, fy: number) => ({ x: fx * width, y: (1 - fy) * height });
  const near = (point: { x: number; y: number }, limit: number) =>
    Math.hypot(point.x - px, point.y - py) <= limit;
  for (let index = shapes.length - 1; index >= 0; index--) {
    const shape = shapes[index];
    const [x, y, w, h] = shape.position;
    if (shape.kind === 'line') {
      const a = toPixels(x, y);
      const b = toPixels(x + w, y + h);
      if (near(a, GRIP_PIXELS)) return { shape, grip: 'start' };
      if (near(b, GRIP_PIXELS)) return { shape, grip: 'end' };
      if (segmentDistance(a, b, px, py) <= LINE_PIXELS) return { shape, grip: 'move' };
      if (shape.textBox && insideBox(shape.textBox, toPixels, px, py))
        return { shape, grip: 'move' };
      continue;
    }
    for (const [grip, cx, cy] of annotationHandles(shape))
      if (near(toPixels(cx, cy), GRIP_PIXELS)) return { shape, grip };
    if (insideBox(shape.position, toPixels, px, py)) return { shape, grip: 'move' };
  }
  return null;
}
//=============================================================================
// Whether a point of the stage is inside a box in figure fractions.
function insideBox(
  [x, y, w, h]: [number, number, number, number],
  toPixels: (fx: number, fy: number) => { x: number; y: number },
  px: number,
  py: number
): boolean {
  const topLeft = toPixels(Math.min(x, x + w), Math.max(y, y + h));
  const bottomRight = toPixels(Math.max(x, x + w), Math.min(y, y + h));
  return px >= topLeft.x && px <= bottomRight.x && py >= topLeft.y && py <= bottomRight.y;
}
//=============================================================================
// The selection handles of a shape, in figure fractions: the two ends of a line;
// the corners and the middles of the sides of a box.
export function annotationHandles(
  shape: Pick<FigureAnnotationShape, 'kind' | 'position'>
): [AnnotationGrip, number, number][] {
  const [x, y, w, h] = shape.position;
  if (shape.kind === 'line')
    return [
      ['start', x, y],
      ['end', x + w, y + h],
    ];
  const left = Math.min(x, x + w);
  const right = Math.max(x, x + w);
  const bottom = Math.min(y, y + h);
  const top = Math.max(y, y + h);
  const middleX = (left + right) / 2;
  const middleY = (bottom + top) / 2;
  return [
    ['sw', left, bottom],
    ['se', right, bottom],
    ['nw', left, top],
    ['ne', right, top],
    ['s', middleX, bottom],
    ['n', middleX, top],
    ['w', left, middleY],
    ['e', right, middleY],
  ];
}
//=============================================================================
function segmentDistance(
  a: { x: number; y: number },
  b: { x: number; y: number },
  px: number,
  py: number
): number {
  const dx = b.x - a.x;
  const dy = b.y - a.y;
  const length = dx * dx + dy * dy;
  const t = length > 0 ? Math.min(1, Math.max(0, ((px - a.x) * dx + (py - a.y) * dy) / length)) : 0;
  return Math.hypot(a.x + t * dx - px, a.y + t * dy - py);
}
//=============================================================================
// The position after dragging a grip by (dx, dy) figure fractions, dy upwards. A
// box dragged past its opposite corner turns over instead of going negative.
export function draggedPosition(
  position: [number, number, number, number],
  grip: AnnotationGrip,
  dx: number,
  dy: number
): [number, number, number, number] {
  let [x, y, w, h] = position;
  switch (grip) {
    case 'move':
      return [x + dx, y + dy, w, h];
    case 'start':
      return [x + dx, y + dy, w - dx, h - dy];
    case 'end':
      return [x, y, w + dx, h + dy];
  }
  // a side moves one edge, a corner two
  if (grip.endsWith('w')) {
    x += dx;
    w -= dx;
  } else if (grip.endsWith('e')) w += dx;
  if (grip.startsWith('s')) {
    y += dy;
    h -= dy;
  } else if (grip.startsWith('n')) h += dy;
  if (w < 0) {
    x += w;
    w = -w;
  }
  if (h < 0) {
    y += h;
    h = -h;
  }
  return [x, y, w, h];
}
//=============================================================================
// The pointer shown over a grip.
export function gripCursor(grip: AnnotationGrip): string {
  if (grip === 'move') return 'move';
  if (grip === 'nw' || grip === 'se') return 'nwse-resize';
  if (grip === 'ne' || grip === 'sw') return 'nesw-resize';
  if (grip === 'n' || grip === 's') return 'ns-resize';
  if (grip === 'e' || grip === 'w') return 'ew-resize';
  return 'crosshair';
}
//=============================================================================
