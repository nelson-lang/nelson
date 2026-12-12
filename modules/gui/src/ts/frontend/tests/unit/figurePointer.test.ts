//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, it } from 'vitest';
import { figurePointerCursor, ROTATE_CURSOR } from '../../src/panels/figurePointer';
//=============================================================================
// the drawing at 1x, or at 2x for the second image of the set
function svgOf(cursor: string, image = 0): string {
  const urls = [...cursor.matchAll(/url\("data:image\/svg\+xml,([^"]*)"\)/g)];
  return urls[image] ? decodeURIComponent(urls[image][1]) : '';
}
//=============================================================================
it('gives the arrow no cursor of its own', () => {
  expect(figurePointerCursor(undefined)).toBeUndefined();
  expect(figurePointerCursor('arrow')).toBeUndefined();
});
//=============================================================================
it('maps the named pointers to the cursors of the browser', () => {
  expect(figurePointerCursor('hand')).toBe('pointer');
  expect(figurePointerCursor('ibeam')).toBe('text');
  expect(figurePointerCursor('watch')).toBe('wait');
  expect(figurePointerCursor('fleur')).toBe('move');
  expect(figurePointerCursor('topl')).toBe('nw-resize');
  expect(figurePointerCursor('botr')).toBe('se-resize');
  expect(figurePointerCursor('left')).toBe('w-resize');
  expect(figurePointerCursor('bottom')).toBe('s-resize');
  expect(figurePointerCursor('crosshair')).toBe('crosshair');
  // a ring and an open cross are drawn, centred on the point
  expect(figurePointerCursor('circle')).toMatch(/\) 8 8, crosshair$/);
  expect(svgOf(figurePointerCursor('circle')!)).toContain('a6 6 0 1 0');
  expect(figurePointerCursor('cross')).toMatch(/\) 8 8, crosshair$/);
  expect(ROTATE_CURSOR).toMatch(/\) 10 10, grab$/);
});
//=============================================================================
it('draws a custom shape with its hot spot', () => {
  // 16-by-16: a black row 3 from column 2 to 5, a white pixel at row 4 column 1
  const data = Array.from({ length: 256 }, (_, k) => {
    const row = Math.floor(k / 16) + 1;
    const column = (k % 16) + 1;
    if (row === 3 && column >= 2 && column <= 5) return '1';
    if (row === 4 && column === 1) return '2';
    return '0';
  }).join('');
  const cursor = figurePointerCursor({ name: 'custom', size: 16, data, hotSpot: [3, 4] })!;
  // [row column] 1-based: x is the column, y the row, from 0
  expect(cursor).toMatch(/\) 3 2, default$/);
  const svg = svgOf(cursor);
  expect(svg).toContain('width="16" height="16"');
  expect(svg).toContain('<rect x="1" y="2" width="4" height="1" fill="#000"/>');
  expect(svg).toContain('<rect x="0" y="3" width="1" height="1" fill="#fff"/>');
  expect(svg.match(/<rect/g)).toHaveLength(2);
  // a hot spot out of the shape stays on its edge
  expect(figurePointerCursor({ name: 'custom', size: 16, data, hotSpot: [32, 32] })).toMatch(
    /\) 15 15, default$/
  );
  // a shape that does not match its size is not drawn
  expect(figurePointerCursor({ name: 'custom', size: 16, data: '12', hotSpot: [1, 1] })).toBe(
    undefined
  );
});
//=============================================================================
it('draws shapes twice as dense for high density screens', () => {
  const cursor = figurePointerCursor('circle')!;
  expect(cursor).toMatch(/^-webkit-image-set\(url\(.*\) 1x, url\(.*\) 2x\) 8 8, crosshair$/);
  expect(svgOf(cursor, 0)).toContain('width="16" height="16" viewBox="0 0 16 16"');
  expect(svgOf(cursor, 1)).toContain('width="32" height="32" viewBox="0 0 16 16"');
  expect(svgOf(ROTATE_CURSOR, 1)).toContain('width="40" height="40" viewBox="0 0 20 20"');
});
//=============================================================================
