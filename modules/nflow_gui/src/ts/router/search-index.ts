//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Cell-indexed view of the obstacles and of the wire occupancy over the routing
// bounds. The A* search reads it instead of building a text key per lookup; the
// occupancy maps stay the reference and the index only points into them.
//=============================================================================
import { pointKey } from './grid.js';
import type { Bounds, Obstacle, Occupancy, OccupancyPointInfo, Point } from './grid.js';
//=============================================================================
/** The cell holds a wire point. */
export const CELL_POINT = 1;
/** A wire edge joins the cell to its right neighbour. */
export const CELL_EDGE_H = 2;
/** A wire edge joins the cell to the cell below. */
export const CELL_EDGE_V = 4;
/** Owner code of an obstacle cell without owner. */
export const OWNER_UNNAMED = 1;
//=============================================================================
export type SearchIndex = {
  bounds: Bounds;
  width: number;
  height: number;
  /** Obstacle owner per cell: 0 free, OWNER_UNNAMED, or a code from ownerCodes. */
  owner: Int32Array;
  ownerCodes: Map<string, number>;
  /** CELL_* bits per cell. */
  flags: Uint8Array;
  /** Occupancy record of a wire point, by cell. */
  pointInfo: Map<number, OccupancyPointInfo>;
  /** Owners of a wire edge, by `cell * 2` (right) or `cell * 2 + 1` (below). */
  edgeOwners: Map<number, Set<string | number>>;
};
//=============================================================================
/** Cell number of a point, or -1 outside the bounds. */
export function searchIndexCell(index: SearchIndex, x: number, y: number): number {
  const b = index.bounds;
  if (x < b.minX || x > b.maxX || y < b.minY || y > b.maxY) return -1;
  return (y - b.minY) * index.width + (x - b.minX);
}
//=============================================================================
export function createSearchIndex(
  bounds: Bounds,
  obstacles: Obstacle[] | null | undefined,
  occupancy: Occupancy
): SearchIndex {
  const width = bounds.maxX - bounds.minX + 1;
  const height = bounds.maxY - bounds.minY + 1;
  const index: SearchIndex = {
    bounds,
    width,
    height,
    owner: new Int32Array(width * height),
    ownerCodes: new Map<string, number>(),
    flags: new Uint8Array(width * height),
    pointInfo: new Map<number, OccupancyPointInfo>(),
    edgeOwners: new Map<number, Set<string | number>>(),
  };
  // Same order as buildObstacleOwners: a later obstacle overwrites an earlier one.
  for (const rect of obstacles || []) {
    const name = rect.owner ?? '';
    let code = OWNER_UNNAMED;
    if (name !== '') {
      code = index.ownerCodes.get(name) ?? 0;
      if (!code) {
        code = index.ownerCodes.size + OWNER_UNNAMED + 1;
        index.ownerCodes.set(name, code);
      }
    }
    const x1 = Math.floor(rect.x1);
    const y1 = Math.floor(rect.y1);
    for (let x = Math.floor(rect.x0); x <= x1; x += 1) {
      for (let y = Math.floor(rect.y0); y <= y1; y += 1) {
        const cell = searchIndexCell(index, x, y);
        if (cell >= 0) index.owner[cell] = code;
      }
    }
  }
  searchIndexSetOccupancy(index, occupancy);
  return index;
}
//=============================================================================
// An edge is indexed from its occupancy key, so only the unit edges a search
// step can ask for are kept.
function markEdge(
  index: SearchIndex,
  occupancy: Occupancy,
  vertical: boolean,
  x: number,
  y: number,
  key: string
) {
  const cell = searchIndexCell(index, x, y);
  if (cell < 0) return;
  if (searchIndexCell(index, vertical ? x : x + 1, vertical ? y + 1 : y) < 0) return;
  const owners = occupancy.edges.get(key);
  if (!owners) return;
  index.flags[cell] |= vertical ? CELL_EDGE_V : CELL_EDGE_H;
  index.edgeOwners.set(cell * 2 + (vertical ? 1 : 0), owners);
}
//=============================================================================
/** Rebuilds the wire part of the index from the occupancy maps. */
export function searchIndexSetOccupancy(index: SearchIndex, occupancy: Occupancy) {
  index.flags.fill(0);
  index.pointInfo.clear();
  index.edgeOwners.clear();
  for (const [key, info] of occupancy.points) {
    const comma = key.indexOf(',');
    const cell = searchIndexCell(index, Number(key.slice(0, comma)), Number(key.slice(comma + 1)));
    if (cell < 0) continue;
    index.flags[cell] |= CELL_POINT;
    index.pointInfo.set(cell, info);
  }
  for (const key of occupancy.edges.keys()) {
    const parts = key.split(':');
    const a = Number(parts[1]);
    const b = Number(parts[2]);
    const c = Number(parts[3]);
    if (parts[0] === 'v') {
      if (c - b === 1) markEdge(index, occupancy, true, a, b, key);
    } else if (b - a === 1) markEdge(index, occupancy, false, a, c, key);
  }
}
//=============================================================================
/** Indexes the points and edges a wire just added to the occupancy. */
export function searchIndexAddWire(
  index: SearchIndex,
  occupancy: Occupancy,
  points: Point[] | null | undefined
) {
  if (!Array.isArray(points)) return;
  for (let i = 0; i < points.length; i += 1) {
    const p = points[i];
    const cell = searchIndexCell(index, p.x, p.y);
    if (cell >= 0) {
      const info = occupancy.points.get(pointKey(p));
      if (info) {
        index.flags[cell] |= CELL_POINT;
        index.pointInfo.set(cell, info);
      }
    }
    if (i === 0) continue;
    // Same key rule as edgeKeyFor.
    const q = points[i - 1];
    if (q.x === p.x) {
      const y0 = q.y < p.y ? q.y : p.y;
      const y1 = q.y < p.y ? p.y : q.y;
      if (y1 - y0 === 1) markEdge(index, occupancy, true, p.x, y0, `v:${p.x}:${y0}:${y1}`);
    } else {
      const x0 = q.x < p.x ? q.x : p.x;
      const x1 = q.x < p.x ? p.x : q.x;
      if (x1 - x0 === 1) markEdge(index, occupancy, false, x0, q.y, `h:${x0}:${x1}:${q.y}`);
    }
  }
}
//=============================================================================
