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
import { rotateBoxSegments } from '../../src/panels/figureRotateBox';
//=============================================================================
it('draws the twelve edges of the plot box seen from above', () => {
  const segments = rotateBoxSegments([1, 1, 1], 0, 90, [0, 0, 120, 120]);
  expect(segments).toHaveLength(12);
  const half = 120 / Math.sqrt(3) / 2;
  // the four vertical edges collapse to the corners of a square around the center
  const points = segments.filter(([x1, y1, x2, y2]) => Math.hypot(x2 - x1, y2 - y1) < 1e-9);
  expect(points).toHaveLength(4);
  for (const [x1, y1] of points) {
    expect(Math.abs(x1 - 60)).toBeCloseTo(half, 9);
    expect(Math.abs(y1 - 60)).toBeCloseTo(half, 9);
  }
});
//=============================================================================
it('keeps the box inside the axes and its size while it turns', () => {
  const rect: [number, number, number, number] = [40, 30, 200, 100];
  for (const [azimuth, elevation] of [
    [-37.5, 30],
    [45, -60],
    [170, 10],
  ]) {
    const segments = rotateBoxSegments([2, 1, 0.5], azimuth, elevation, rect);
    for (const [x1, y1, x2, y2] of segments) {
      for (const [x, y] of [
        [x1, y1],
        [x2, y2],
      ]) {
        // within the circle of the largest square of the axes
        expect(Math.hypot(x - 140, y - 80)).toBeLessThanOrEqual(50 + 1e-9);
      }
    }
  }
  // a flat aspect: the longest side sets the size
  const flat = rotateBoxSegments([2, 1, 0.5], 0, 90, rect);
  const xs = flat.flatMap(([x1, , x2]) => [x1, x2]);
  expect(Math.max(...xs) - Math.min(...xs)).toBeCloseTo(100 / Math.sqrt(3), 9);
});
//=============================================================================
