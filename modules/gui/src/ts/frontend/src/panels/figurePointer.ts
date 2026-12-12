//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The Pointer of a figure as a CSS cursor. A custom shape comes as a character per pixel,
// row by row: '1' black, '2' white, '0' transparent; its hot spot is [row column].
//=============================================================================
export interface FigurePointerShape {
  name: 'custom';
  size: number;
  data: string;
  hotSpot: [number, number];
}
export type FigurePointer = string | FigurePointerShape;
//=============================================================================
const NAMED: Record<string, string> = {
  ibeam: 'text',
  crosshair: 'crosshair',
  watch: 'wait',
  topl: 'nw-resize',
  topr: 'ne-resize',
  botl: 'sw-resize',
  botr: 'se-resize',
  fleur: 'move',
  left: 'w-resize',
  right: 'e-resize',
  top: 'n-resize',
  bottom: 's-resize',
  hand: 'pointer',
};
//=============================================================================
function svgUrl(svg: string): string {
  return `url("data:image/svg+xml,${encodeURIComponent(svg)}")`;
}
//=============================================================================
// an image-set keeps the drawing sharp on high density screens
let imageSetChecked = false;
let imageSetSupported = true;
function hasImageSet(sample: string): boolean {
  if (!imageSetChecked) {
    imageSetChecked = true;
    if (typeof CSS !== 'undefined' && typeof CSS.supports === 'function') {
      imageSetSupported = CSS.supports('cursor', sample);
    }
  }
  return imageSetSupported;
}
//=============================================================================
// an SVG drawn in a size-by-size box, with its hot spot at x y from the top left
function svgCursor(
  body: string,
  size: number,
  x: number,
  y: number,
  fallback: string,
  attributes = ''
): string {
  const svg = (scale: number) =>
    `<svg xmlns="http://www.w3.org/2000/svg" width="${size * scale}" height="${
      size * scale
    }" viewBox="0 0 ${size} ${size}"${attributes}>${body}</svg>`;
  const tail = ` ${x} ${y}, ${fallback}`;
  const sharp = `-webkit-image-set(${svgUrl(svg(1))} 1x, ${svgUrl(svg(2))} 2x)${tail}`;
  return hasImageSet(sharp) ? sharp : `${svgUrl(svg(1))}${tail}`;
}
//=============================================================================
// black strokes over a white halo, as the cursors of the system
function haloed(shape: string, width: number): string {
  return (
    `<path d="${shape}" fill="none" stroke="#fff" stroke-width="${width + 2}" ` +
    `stroke-linecap="round" stroke-linejoin="round"/>` +
    `<path d="${shape}" fill="none" stroke="#000" stroke-width="${width}" ` +
    `stroke-linecap="round" stroke-linejoin="round"/>`
  );
}
//=============================================================================
// a ring, and a cross open at its centre
const CIRCLE = svgCursor(haloed('M8 2a6 6 0 1 0 0.01 0', 1), 16, 8, 8, 'crosshair');
const CROSS = svgCursor(haloed('M8 1v5M8 10v5M1 8h5M10 8h5', 1), 16, 8, 8, 'crosshair');
//=============================================================================
// The 3-D rotation mode: a circular arrow.
export const ROTATE_CURSOR = svgCursor(
  haloed('M15.5 7A6 6 0 1 0 16 12', 1.5) +
    '<path d="M12 6.5l5-1.5-0.5 5z" fill="#000" stroke="#fff" stroke-width="1"/>',
  20,
  10,
  10,
  'grab'
);
//=============================================================================
function shapeCursor(shape: FigurePointerShape): string | undefined {
  const size = shape.size;
  if (!(size > 0) || shape.data.length !== size * size) return undefined;
  // one rectangle per run of a colour along a row
  let rects = '';
  for (let row = 0; row < size; row++) {
    let column = 0;
    while (column < size) {
      const value = shape.data[row * size + column];
      let end = column + 1;
      while (end < size && shape.data[row * size + end] === value) end++;
      if (value === '1' || value === '2') {
        const fill = value === '1' ? '#000' : '#fff';
        rects += `<rect x="${column}" y="${row}" width="${
          end - column
        }" height="1" fill="${fill}"/>`;
      }
      column = end;
    }
  }
  const clamp = (v: number) => Math.min(size - 1, Math.max(0, Math.round(v) - 1));
  return svgCursor(
    rects,
    size,
    clamp(shape.hotSpot[1]),
    clamp(shape.hotSpot[0]),
    'default',
    ' shape-rendering="crispEdges"'
  );
}
//=============================================================================
// undefined: the arrow, the cursor the page shows without one
export function figurePointerCursor(pointer: FigurePointer | undefined): string | undefined {
  if (pointer === undefined) return undefined;
  if (typeof pointer !== 'string') return shapeCursor(pointer);
  if (pointer === 'circle') return CIRCLE;
  if (pointer === 'cross') return CROSS;
  return NAMED[pointer];
}
//=============================================================================
