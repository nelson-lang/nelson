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
function svgCursor(svg: string, x: number, y: number, fallback: string): string {
  return `url("data:image/svg+xml,${encodeURIComponent(svg)}") ${x} ${y}, ${fallback}`;
}
//=============================================================================
// a ring, and a cross open at its centre, both black on a white outline
const CIRCLE = svgCursor(
  '<svg xmlns="http://www.w3.org/2000/svg" width="16" height="16">' +
    '<circle cx="8" cy="8" r="6" fill="none" stroke="#fff" stroke-width="3"/>' +
    '<circle cx="8" cy="8" r="6" fill="none" stroke="#000" stroke-width="1"/></svg>',
  8,
  8,
  'crosshair'
);
const CROSS = svgCursor(
  '<svg xmlns="http://www.w3.org/2000/svg" width="16" height="16">' +
    '<path d="M8 1v5M8 10v5M1 8h5M10 8h5" stroke="#fff" stroke-width="3"/>' +
    '<path d="M8 1v5M8 10v5M1 8h5M10 8h5" stroke="#000" stroke-width="1"/></svg>',
  8,
  8,
  'crosshair'
);
//=============================================================================
// The 3-D rotation mode: a circular arrow.
export const ROTATE_CURSOR = svgCursor(
  '<svg xmlns="http://www.w3.org/2000/svg" width="20" height="20">' +
    '<path d="M15.5 7A6 6 0 1 0 16 12" fill="none" stroke="#fff" stroke-width="4"/>' +
    '<path d="M15.5 7A6 6 0 1 0 16 12" fill="none" stroke="#000" stroke-width="1.5"/>' +
    '<path d="M12 6.5l5-1.5-0.5 5z" fill="#000" stroke="#fff" stroke-width="1"/></svg>',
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
  const svg =
    `<svg xmlns="http://www.w3.org/2000/svg" width="${size}" height="${size}" ` +
    `shape-rendering="crispEdges">${rects}</svg>`;
  const clamp = (v: number) => Math.min(size - 1, Math.max(0, Math.round(v) - 1));
  return svgCursor(svg, clamp(shape.hotSpot[1]), clamp(shape.hotSpot[0]), 'default');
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
