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
import {
  backToFrontOrder,
  boxDepthRange,
  depthGroups,
  gridTrianglePiece,
  meshTriangleKeys,
  orderPieces,
  type SortablePiece,
} from '../../src/panels/figureTranslucentOrder';
//=============================================================================
type Vec3 = [number, number, number];
const identity = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
// Orthographic projection whose clip depth grows away from the viewer.
const projection = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, -0.1, 0, 0, 0, 0, 1];
const sub = (a: Vec3, b: Vec3): Vec3 => [a[0] - b[0], a[1] - b[1], a[2] - b[2]];
const cross = (a: Vec3, b: Vec3): Vec3 => [
  a[1] * b[2] - a[2] * b[1],
  a[2] * b[0] - a[0] * b[2],
  a[0] * b[1] - a[1] * b[0],
];
const unit = (a: Vec3): Vec3 => {
  const norm = Math.hypot(...a);
  return [a[0] / norm, a[1] / norm, a[2] / norm];
};
// A view from a direction, as a column-major model matrix into eye space.
function viewFrom(direction: Vec3): number[] {
  const z = unit(direction);
  const x = unit(cross([0, 0, 1], z));
  const y = cross(z, x);
  return [x[0], y[0], z[0], 0, x[1], y[1], z[1], 0, x[2], y[2], z[2], 0, 0, 0, 0, 1];
}
const toEye = (model: number[], p: Vec3): Vec3 => [
  model[0] * p[0] + model[4] * p[1] + model[8] * p[2],
  model[1] * p[0] + model[5] * p[1] + model[9] * p[2],
  model[2] * p[0] + model[6] * p[1] + model[10] * p[2],
];
// A 5 by 5 grid over [-1, 1] squared, laid in the plane the mapping gives.
function planeGrid(place: (p: number, q: number) => Vec3) {
  const n = 5;
  const channels = [0, 1, 2].map(() => new Float32Array(n * n));
  for (let row = 0; row < n; row++) {
    for (let col = 0; col < n; col++) {
      const point = place(-1 + (2 * col) / (n - 1), -1 + (2 * row) / (n - 1));
      for (let axis = 0; axis < 3; axis++) channels[axis][row * n + col] = point[axis];
    }
  }
  const channel = (values: Float32Array) => ({ values, width: n, height: n });
  const at = (vertex: number): Vec3 => {
    // Vertex numbers of the fill program: six per cell, corners (row, col) offsets.
    const corners = [
      [0, 0],
      [1, 0],
      [1, 1],
      [0, 0],
      [1, 1],
      [0, 1],
    ];
    const cell = Math.floor(vertex / 6);
    const row = Math.floor(cell / (n - 1)) + corners[vertex % 6][0];
    const col = (cell % (n - 1)) + corners[vertex % 6][1];
    return [channels[0][row * n + col], channels[1][row * n + col], channels[2][row * n + col]];
  };
  return {
    piece: gridTrianglePiece(
      n,
      n,
      channel(channels[0]),
      channel(channels[1]),
      channel(channels[2])
    ),
    at,
  };
}
//=============================================================================
describe('figureTranslucentOrder', () => {
  it('groups objects whose depth ranges overlap, farthest group first', () => {
    const groups = depthGroups([
      { near: 0.0, far: 0.2 },
      { near: 0.5, far: 0.9 },
      { near: 0.1, far: 0.3 },
      { near: 0.6, far: 0.7 },
    ]);
    expect(groups).toEqual([
      [1, 3],
      [2, 0],
    ]);
    expect(depthGroups([{ near: 0, far: 1 }])).toEqual([[0]]);
    expect(depthGroups([])).toEqual([]);
  });

  it('gives the depth range of a box under a view', () => {
    const range = boxDepthRange([0, 1, 0, 1, -1, 2], identity, projection);
    expect(range.near).toBeCloseTo(-0.2);
    expect(range.far).toBeCloseTo(0.1);
  });

  it('orders depths farthest first with the small and the large sort alike', () => {
    expect(Array.from(backToFrontOrder([0.1, 0.5, 0.3, 0.5], 4))).toEqual([1, 3, 2, 0]);
    const count = 20000;
    const depths = new Float32Array(count);
    for (let k = 0; k < count; k++) depths[k] = Math.sin(k * 12.9898) * 0.5;
    const order = backToFrontOrder(depths, count);
    expect(new Set(order).size).toBe(count);
    // The bucket sort keeps the order to one bucket of the depth span.
    const bucket = 1 / 65535;
    for (let k = 1; k < count; k++) {
      expect(depths[order[k]]).toBeLessThanOrEqual(depths[order[k - 1]] + bucket);
    }
  });

  it('numbers the faces of a grid as the fill program and skips cells with a hole', () => {
    const hole = 1e38;
    const z = new Float32Array([0, 0, 0, 0, hole, 0, 0, 0, 0]);
    const x = new Float32Array([0, 1, 2, 0, 1, 2, 0, 1, 2]);
    const y = new Float32Array([0, 0, 0, 1, 1, 1, 2, 2, 2]);
    const piece = gridTrianglePiece(
      3,
      3,
      { values: x, width: 3, height: 3 },
      { values: y, width: 3, height: 3 },
      { values: z, width: 3, height: 3 }
    );
    // Every cell touches the centre vertex, which is a hole.
    expect(piece.elements.length).toBe(0);
    const whole = gridTrianglePiece(
      2,
      3,
      { values: new Float32Array([0, 1, 2, 0, 1, 2]), width: 3, height: 2 },
      { values: new Float32Array([0, 0, 0, 1, 1, 1]), width: 3, height: 2 },
      { values: new Float32Array([0, 0, 0, 0, 0, 4]), width: 3, height: 2 }
    );
    expect(Array.from(whole.elements)).toEqual([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]);
    // Both triangles of a cell share the centre of the cell.
    expect(Array.from(whole.keys.slice(6, 12))).toEqual([1.5, 0.5, 1, 1.5, 0.5, 1]);
    expect(whole.box).toEqual([0, 2, 0, 1, 0, 4]);
  });

  it('keeps the triangle centres and the box of a mesh', () => {
    const order = meshTriangleKeys([0, 0, 0, 3, 0, 0, 0, 3, 0, 0, 0, 3], [0, 1, 2, 0, 1, 3]);
    expect(Array.from(order.keys)).toEqual([1, 1, 0, 1, 0, 1]);
    expect(order.box).toEqual([0, 3, 0, 3, 0, 3]);
  });

  it('interleaves the triangles of several objects in runs', () => {
    const near: SortablePiece = {
      keys: new Float32Array([0, 0, -1, 0, 0, 5]),
      elements: new Uint32Array([0, 1, 2, 3, 4, 5]),
      model: identity,
      projection,
    };
    const middle: SortablePiece = {
      keys: new Float32Array([0, 0, 2]),
      elements: new Uint32Array([7, 8, 9]),
      model: identity,
      projection,
    };
    const result = orderPieces([near, middle]);
    // Farthest is the lowest z: first the triangle at -1, then 2, then 5.
    expect(result.runs).toEqual([
      { piece: 0, first: 0, count: 3 },
      { piece: 1, first: 0, count: 3 },
      { piece: 0, first: 3, count: 3 },
    ]);
    expect(Array.from(result.elements[0])).toEqual([0, 1, 2, 3, 4, 5]);
    expect(Array.from(result.elements[1])).toEqual([7, 8, 9]);
  });

  it('bounds the runs of objects that alternate at every triangle', () => {
    const count = 1000;
    // Two objects whose triangles alternate in depth: 2000 runs when fully sorted.
    const piece = (offset: number): SortablePiece => {
      const keys = new Float32Array(count * 3);
      const elements = new Uint32Array(count * 3);
      for (let t = 0; t < count; t++) {
        keys[t * 3 + 2] = 2 * t + offset;
        elements.set([t * 3, t * 3 + 1, t * 3 + 2], t * 3);
      }
      return { keys, elements, model: identity, projection };
    };
    expect(orderPieces([piece(0), piece(1)], 5000).runs.length).toBe(2000);
    const limited = orderPieces([piece(0), piece(1)], 100);
    expect(limited.runs.length).toBeLessThanOrEqual(100);
    // Slices still go farthest first: the first run holds the lowest z of the first object.
    expect(limited.runs[0]).toEqual({ piece: 0, first: 0, count: 60 });
    expect(Array.from(limited.elements[0].slice(0, 3))).toEqual([0, 1, 2]);
    expect(limited.runs.reduce((sum, run) => sum + run.count, 0)).toBe(2 * count * 3);
  });

  it('blends three crossing planes in depth order wherever they overlap', () => {
    const planes = [
      planeGrid((p, q) => [p, q, 0]),
      planeGrid((p, q) => [p, 0, q]),
      planeGrid((p, q) => [0, p, q]),
    ];
    for (const direction of [
      [-1.5, -2, 1.6],
      [1, -2, 1.2],
      [2, 1, 0.5],
    ] as Vec3[]) {
      const model = viewFrom(direction);
      const result = orderPieces(
        planes.map(({ piece }) => ({
          keys: piece.keys,
          elements: piece.elements,
          model,
          projection,
        }))
      );
      // Triangles in drawing order, in eye space.
      const drawn: Vec3[][] = [];
      for (const run of result.runs) {
        const elements = result.elements[run.piece];
        for (let k = run.first; k < run.first + run.count; k += 3) {
          drawn.push([0, 1, 2].map((j) => toEye(model, planes[run.piece].at(elements[k + j]))));
        }
      }
      expect(drawn.length).toBe(96);
      // At sample points of the screen, what is drawn later must be nearer the viewer.
      let wrong = 0;
      let overlaps = 0;
      for (let sx = -1.5; sx <= 1.5; sx += 0.0371) {
        for (let sy = -1.5; sy <= 1.5; sy += 0.0371) {
          let last = -Infinity;
          for (const triangle of drawn) {
            const depth = depthInside(triangle, sx, sy);
            if (depth === null) continue;
            overlaps++;
            if (depth < last - 1e-6) wrong++;
            last = Math.max(last, depth);
          }
        }
      }
      expect(overlaps).toBeGreaterThan(1000);
      expect(wrong).toBe(0);
    }
  });
});
//=============================================================================
// Eye depth (larger is nearer) of a triangle at a screen point well inside it, else null.
function depthInside(triangle: Vec3[], x: number, y: number): number | null {
  const [a, b, c] = triangle;
  const ab = sub(b, a);
  const ac = sub(c, a);
  const area = ab[0] * ac[1] - ab[1] * ac[0];
  if (Math.abs(area) < 1e-9) return null;
  const u = ((x - a[0]) * ac[1] - (y - a[1]) * ac[0]) / area;
  const v = (ab[0] * (y - a[1]) - ab[1] * (x - a[0])) / area;
  const margin = 1e-3;
  if (u < margin || v < margin || u + v > 1 - margin) return null;
  return a[2] + u * ab[2] + v * ac[2];
}
//=============================================================================
