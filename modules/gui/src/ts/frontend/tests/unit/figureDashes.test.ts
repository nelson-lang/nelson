//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it } from 'vitest';
import { traceDashedPolyline } from '../../src/panels/figureCanvasPainter';
import { lineSegmentStartDistances } from '../../src/panels/figureWebGlRenderer';
import { PEEL_DEPTH_TOLERANCE, PEEL_FRAGMENT_GLSL } from '../../src/panels/figureDepthPeel';
//=============================================================================
// The drawn pieces [start, end] of a path traced along the x axis.
function drawnPieces(points: [number, number][], dash: number[]): [number, number][] {
  const pieces: [number, number][] = [];
  let start = 0;
  let x = 0;
  traceDashedPolyline(
    {
      moveTo: (nx: number) => {
        if (x > start) pieces.push([start, x]);
        start = nx;
        x = nx;
      },
      lineTo: (nx: number) => {
        x = nx;
      },
    },
    points,
    dash
  );
  if (x > start) pieces.push([start, x]);
  return pieces;
}
//=============================================================================
describe('dashed polylines on the 2-D canvas', () => {
  it('keeps the pattern running along many short segments', () => {
    const points: [number, number][] = [];
    for (let k = 0; k < 400; k++) points.push([54.7 + 1.2419 * k, 201.33]);
    const pieces = drawnPieces(points, [10.6667, 10.6667]);
    const dashes = pieces.slice(0, -1).map(([a, b]) => b - a);
    expect(dashes.length).toBeGreaterThan(20);
    for (const length of dashes) expect(length).toBeCloseTo(10.6667, 3);
    for (let k = 1; k < pieces.length; k++) {
      expect(pieces[k][0] - pieces[k - 1][1]).toBeCloseTo(10.6667, 3);
    }
  });

  it('draws a solid polyline when the pattern is empty', () => {
    const pieces = drawnPieces(
      [
        [0, 0],
        [5, 0],
        [9, 0],
      ],
      []
    );
    expect(pieces).toEqual([[0, 9]]);
  });
});
//=============================================================================
describe('dash distances of GPU lines', () => {
  it('carries the distance across a vertex the mesh repeats', () => {
    // Two segments of 3 and 4 pixels, the shared vertex written twice.
    const positions = [0, 0, 0, 3, 0, 0, 3, 0, 0, 7, 0, 0];
    const indices = [0, 1, 2, 3];
    const identity = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
    const distances = lineSegmentStartDistances(positions, indices, identity, identity, 2, 2);
    expect(Array.from(distances)).toEqual([0, 3]);
  });

  it('starts a new polyline where a segment does not continue the previous one', () => {
    const positions = [0, 0, 0, 3, 0, 0, 5, 0, 0, 7, 0, 0];
    const indices = [0, 1, 2, 3];
    const identity = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
    const distances = lineSegmentStartDistances(positions, indices, identity, identity, 2, 2);
    expect(Array.from(distances)).toEqual([0, 0]);
  });
});
//=============================================================================
describe('depth peeling tolerance', () => {
  it('keeps a fragment of the layer peeled before out of the next layer', () => {
    expect(PEEL_DEPTH_TOLERANCE).toBeGreaterThan(0);
    expect(PEEL_DEPTH_TOLERANCE).toBeLessThan(1e-4);
    expect(PEEL_FRAGMENT_GLSL).toContain(PEEL_DEPTH_TOLERANCE.toExponential());
  });
});
//=============================================================================
