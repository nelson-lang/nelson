//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Back-to-front order of the see-through faces of objects that overlap in depth: the
// triangles of all of them are sorted together, so faces that cross blend in depth order.
//=============================================================================
export type DepthRange = { near: number; far: number };
// Triangles of one object, with the point that orders each of them.
export type SortablePiece = {
  // One point per triangle (x, y, z), in the coordinates the model matrix takes.
  keys: Float32Array;
  // The element indices of each triangle, three per triangle.
  elements: Uint32Array;
  model: ArrayLike<number>;
  projection: ArrayLike<number>;
};
// A stretch of one piece's ordered elements to draw before the next run.
export type OrderedRun = { piece: number; first: number; count: number };
export type PieceOrder = { elements: Uint32Array[]; runs: OrderedRun[] };
export type GridChannelValues = { values?: Float32Array; width: number; height: number };
export type GridPiece = { keys: Float32Array; elements: Uint32Array; box: number[] };
//=============================================================================
// Below this count a comparison sort is quicker than the bucket sort.
const SMALL_SORT = 4096;
const BUCKETS = 65536;
// Each run is a draw call with its own state, so their number is kept bounded.
const MAX_RUNS = 1024;
// Grid arrays mark a missing vertex with a huge value.
const GRID_HOLE = 1e37;
let bucketCounts: Uint32Array | null = null;
//=============================================================================
// Clip-space depth range of a box [xmin, xmax, ymin, ymax, zmin, zmax] under a view.
export function boxDepthRange(
  box: ArrayLike<number>,
  model: ArrayLike<number>,
  projection: ArrayLike<number>
): DepthRange {
  const [z, w] = depthRows(model, projection);
  let near = Infinity;
  let far = -Infinity;
  for (let corner = 0; corner < 8; corner++) {
    const x = box[corner & 1 ? 1 : 0];
    const y = box[corner & 2 ? 3 : 2];
    const h = box[corner & 4 ? 5 : 4];
    const depth =
      (z[0] * x + z[1] * y + z[2] * h + z[3]) / (w[0] * x + w[1] * y + w[2] * h + w[3] || 1);
    near = Math.min(near, depth);
    far = Math.max(far, depth);
  }
  return { near, far };
}
//=============================================================================
// Objects whose depth ranges overlap go in one group; groups come farthest first, and
// each one lists its objects farthest first.
export function depthGroups(ranges: DepthRange[]): number[][] {
  const order = ranges.map((_, index) => index);
  order.sort((a, b) => ranges[b].far - ranges[a].far || a - b);
  const groups: number[][] = [];
  let nearest = Infinity;
  for (const index of order) {
    const range = ranges[index];
    if (groups.length > 0 && range.far > nearest) {
      groups[groups.length - 1].push(index);
      nearest = Math.min(nearest, range.near);
    } else {
      groups.push([index]);
      nearest = range.near;
    }
  }
  return groups;
}
//=============================================================================
// Indices of the depths, farthest (largest) first; equal depths keep their order.
export function backToFrontOrder(depths: ArrayLike<number>, count: number): Uint32Array {
  const order = new Uint32Array(count);
  for (let k = 0; k < count; k++) order[k] = k;
  if (count < 2) return order;
  if (count <= SMALL_SORT) {
    order.sort((a, b) => depths[b] - depths[a] || a - b);
    return order;
  }
  let lowest = Infinity;
  let highest = -Infinity;
  for (let k = 0; k < count; k++) {
    const depth = depths[k];
    if (depth < lowest) lowest = depth;
    if (depth > highest) highest = depth;
  }
  if (!(highest > lowest)) return order;
  // Bucket of each depth, the farthest in the first bucket.
  const scale = (BUCKETS - 1) / (highest - lowest);
  const buckets = new Uint16Array(count);
  const counts = (bucketCounts ??= new Uint32Array(BUCKETS));
  counts.fill(0);
  for (let k = 0; k < count; k++) {
    const bucket = BUCKETS - 1 - Math.floor((depths[k] - lowest) * scale);
    buckets[k] = bucket;
    counts[bucket]++;
  }
  let start = 0;
  for (let bucket = 0; bucket < BUCKETS; bucket++) {
    const size = counts[bucket];
    counts[bucket] = start;
    start += size;
  }
  for (let k = 0; k < count; k++) order[counts[buckets[k]]++] = k;
  return order;
}
//=============================================================================
// Sorts the triangles of all pieces together, farthest first. Each piece gets its
// elements in that order, and the runs say which piece draws which stretch next.
export function orderPieces(pieces: SortablePiece[], maxRuns = MAX_RUNS): PieceOrder {
  const offsets = new Uint32Array(pieces.length + 1);
  for (let k = 0; k < pieces.length; k++) {
    offsets[k + 1] = offsets[k] + Math.floor(pieces[k].elements.length / 3);
  }
  const total = offsets[pieces.length];
  const depths = new Float32Array(total);
  const owners = new Uint32Array(total);
  for (let k = 0; k < pieces.length; k++) {
    const piece = pieces[k];
    const [z, w] = depthRows(piece.model, piece.projection);
    const keys = piece.keys;
    for (let t = 0, g = offsets[k]; g < offsets[k + 1]; t += 3, g++) {
      const x = keys[t];
      const y = keys[t + 1];
      const h = keys[t + 2];
      depths[g] =
        (z[0] * x + z[1] * y + z[2] * h + z[3]) / (w[0] * x + w[1] * y + w[2] * h + w[3] || 1);
      owners[g] = k;
    }
  }
  const order = limitRuns(backToFrontOrder(depths, total), owners, pieces.length, maxRuns);
  const elements = pieces.map((piece) => new Uint32Array(piece.elements.length));
  const cursors = new Uint32Array(pieces.length);
  const runs: OrderedRun[] = [];
  let run: OrderedRun | null = null;
  for (let n = 0; n < total; n++) {
    const g = order[n];
    const k = owners[g];
    const source = (g - offsets[k]) * 3;
    const target = cursors[k];
    const from = pieces[k].elements;
    const to = elements[k];
    to[target] = from[source];
    to[target + 1] = from[source + 1];
    to[target + 2] = from[source + 2];
    cursors[k] = target + 3;
    if (run && run.piece === k) {
      run.count += 3;
    } else {
      run = { piece: k, first: target, count: 3 };
      runs.push(run);
    }
  }
  return { elements, runs };
}
//=============================================================================
// Centre of each triangle of a mesh, and its box [xmin, xmax, ymin, ymax, zmin, zmax].
export function meshTriangleKeys(
  positions: ArrayLike<number>,
  triangles: ArrayLike<number>
): { keys: Float32Array; box: number[] } {
  const count = Math.floor(triangles.length / 3);
  const keys = new Float32Array(count * 3);
  for (let t = 0; t < count; t++) {
    for (let axis = 0; axis < 3; axis++) {
      keys[t * 3 + axis] =
        (positions[triangles[t * 3] * 3 + axis] +
          positions[triangles[t * 3 + 1] * 3 + axis] +
          positions[triangles[t * 3 + 2] * 3 + axis]) /
        3;
    }
  }
  const box = [Infinity, -Infinity, Infinity, -Infinity, Infinity, -Infinity];
  for (let k = 0; k + 2 < positions.length; k += 3) {
    for (let axis = 0; axis < 3; axis++) {
      const value = positions[k + axis];
      if (value < box[axis * 2]) box[axis * 2] = value;
      if (value > box[axis * 2 + 1]) box[axis * 2 + 1] = value;
    }
  }
  return { keys, box };
}
//=============================================================================
// The faces of a surface grid as the grid painter draws them: two triangles per whole
// cell, numbered by vertex as (v00, v10, v11) then (v00, v11, v01). Both triangles of a
// cell are ordered by the centre of the cell, so a cell is never split by the sort.
export function gridTrianglePiece(
  rows: number,
  cols: number,
  x: GridChannelValues,
  y: GridChannelValues,
  z: GridChannelValues
): GridPiece {
  const at = (channel: GridChannelValues, row: number, col: number): number => {
    const values = channel.values;
    if (!values) return 0;
    const width = channel.width || 1;
    const height = channel.height || 1;
    return values[Math.min(row, height - 1) * width + Math.min(col, width - 1)] ?? 0;
  };
  const box = [Infinity, -Infinity, Infinity, -Infinity, Infinity, -Infinity];
  const point = new Float64Array(12);
  const keys: number[] = [];
  const elements: number[] = [];
  for (let row = 0; row + 1 < rows; row++) {
    for (let col = 0; col + 1 < cols; col++) {
      let whole = true;
      for (let corner = 0; corner < 4 && whole; corner++) {
        const r = row + (corner >> 1);
        const c = col + (corner & 1);
        point[corner * 3] = at(x, r, c);
        point[corner * 3 + 1] = at(y, r, c);
        point[corner * 3 + 2] = at(z, r, c);
        whole = point[corner * 3] <= GRID_HOLE && point[corner * 3 + 1] <= GRID_HOLE;
        whole &&= point[corner * 3 + 2] <= GRID_HOLE;
      }
      if (!whole) continue;
      const center = [0, 0, 0];
      for (let corner = 0; corner < 4; corner++) {
        for (let axis = 0; axis < 3; axis++) {
          const value = point[corner * 3 + axis];
          center[axis] += value / 4;
          if (value < box[axis * 2]) box[axis * 2] = value;
          if (value > box[axis * 2 + 1]) box[axis * 2 + 1] = value;
        }
      }
      const first = (row * (cols - 1) + col) * 6;
      keys.push(...center, ...center);
      elements.push(first, first + 1, first + 2, first + 3, first + 4, first + 5);
    }
  }
  return { keys: Float32Array.from(keys), elements: Uint32Array.from(elements), box };
}
//=============================================================================
// When the sorted triangles switch object too often, cuts them into slices of equal
// size and draws each object once per slice, so the order is only kept between slices.
function limitRuns(
  order: Uint32Array,
  owners: Uint32Array,
  pieceCount: number,
  maxRuns: number
): Uint32Array {
  let runs = 0;
  for (let n = 0; n < order.length; n++) {
    if (n === 0 || owners[order[n]] !== owners[order[n - 1]]) runs++;
  }
  if (runs <= maxRuns || pieceCount < 2) return order;
  const slices = Math.max(1, Math.floor(maxRuns / pieceCount));
  const size = Math.ceil(order.length / slices);
  const grouped = new Uint32Array(order.length);
  let target = 0;
  for (let start = 0; start < order.length; start += size) {
    const end = Math.min(order.length, start + size);
    for (let piece = 0; piece < pieceCount; piece++) {
      for (let n = start; n < end; n++) {
        if (owners[order[n]] === piece) grouped[target++] = order[n];
      }
    }
  }
  return grouped;
}
//=============================================================================
// The rows of projection * model that give the clip z and w of a point.
function depthRows(model: ArrayLike<number>, projection: ArrayLike<number>): [number[], number[]] {
  const row = (r: number): number[] =>
    [0, 1, 2, 3].map(
      (column) =>
        projection[r] * model[column * 4] +
        projection[4 + r] * model[column * 4 + 1] +
        projection[8 + r] * model[column * 4 + 2] +
        projection[12 + r] * model[column * 4 + 3]
    );
  return [row(2), row(3)];
}
//=============================================================================
