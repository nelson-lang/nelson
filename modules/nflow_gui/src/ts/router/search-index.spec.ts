//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import {
  CELL_EDGE_H,
  CELL_EDGE_V,
  CELL_POINT,
  OWNER_UNNAMED,
  createSearchIndex,
  searchIndexAddWire,
  searchIndexCell,
  searchIndexSetOccupancy,
} from './search-index.js';
import { buildObstacleOwners, buildOccupancy, occupancyAddWire, pointKeyInt } from './grid.js';
import type { Bounds, Obstacle, Point } from './grid.js';
//=============================================================================
const bounds: Bounds = { minX: -2, minY: -1, maxX: 7, maxY: 6 };
// An L shaped wire: right along y = 1, then down along x = 4.
const wire: Point[] = [
  { x: 0, y: 1 },
  { x: 1, y: 1 },
  { x: 2, y: 1 },
  { x: 3, y: 1 },
  { x: 4, y: 1 },
  { x: 4, y: 2 },
  { x: 4, y: 3 },
];
const meta = { from: 'a:out:0', to: 'b:in:0', key: 'k1' };
//=============================================================================
describe('search index', () => {
  test('searchIndexCell numbers the cells row by row and rejects outside points', () => {
    const index = createSearchIndex(bounds, [], buildOccupancy([]));
    expect(index.width).toBe(10);
    expect(index.height).toBe(8);
    expect(searchIndexCell(index, -2, -1)).toBe(0);
    expect(searchIndexCell(index, 7, -1)).toBe(9);
    expect(searchIndexCell(index, -2, 0)).toBe(10);
    expect(searchIndexCell(index, 7, 6)).toBe(79);
    expect(searchIndexCell(index, -3, 0)).toBe(-1);
    expect(searchIndexCell(index, 8, 0)).toBe(-1);
    expect(searchIndexCell(index, 0, -2)).toBe(-1);
    expect(searchIndexCell(index, 0, 7)).toBe(-1);
  });

  test('obstacle owners match buildObstacleOwners, the later obstacle winning', () => {
    const obstacles: Obstacle[] = [
      { x0: 0, y0: 0, x1: 3, y1: 2, owner: 'a' },
      { x0: 2, y0: 1, x1: 5, y1: 4, owner: 'b' },
      { x0: 6, y0: 5, x1: 9, y1: 9 },
    ];
    const index = createSearchIndex(bounds, obstacles, buildOccupancy([]));
    const owners = buildObstacleOwners(obstacles) as Map<number, string>;
    const nameOf = new Map<number, string>([[OWNER_UNNAMED, '']]);
    index.ownerCodes.forEach((code, name) => nameOf.set(code, name));
    for (let y = bounds.minY; y <= bounds.maxY; y += 1) {
      for (let x = bounds.minX; x <= bounds.maxX; x += 1) {
        const code = index.owner[searchIndexCell(index, x, y)];
        const expected = owners.get(pointKeyInt(x, y));
        if (expected === undefined) expect(code).toBe(0);
        else expect(nameOf.get(code)).toBe(expected);
      }
    }
    expect(index.owner[searchIndexCell(index, 2, 1)]).toBe(index.ownerCodes.get('b'));
    expect(index.owner[searchIndexCell(index, 7, 6)]).toBe(OWNER_UNNAMED);
  });

  test('indexes the points and unit edges of the occupancy', () => {
    const occupancy = buildOccupancy([{ points: wire, meta }]);
    const index = createSearchIndex(bounds, [], occupancy);
    for (const p of wire) {
      const cell = searchIndexCell(index, p.x, p.y);
      expect(index.flags[cell] & CELL_POINT).toBe(CELL_POINT);
      expect(index.pointInfo.get(cell)).toBe(occupancy.points.get(`${p.x},${p.y}`));
    }
    // Horizontal edges are held by their left cell, vertical ones by their top cell.
    const corner = searchIndexCell(index, 4, 1);
    expect(index.flags[searchIndexCell(index, 3, 1)] & CELL_EDGE_H).toBe(CELL_EDGE_H);
    expect(index.flags[corner] & CELL_EDGE_H).toBe(0);
    expect(index.flags[corner] & CELL_EDGE_V).toBe(CELL_EDGE_V);
    expect(index.flags[searchIndexCell(index, 4, 3)] & CELL_EDGE_V).toBe(0);
    expect(index.edgeOwners.get(searchIndexCell(index, 3, 1) * 2)).toBe(
      occupancy.edges.get('h:3:4:1')
    );
    expect(index.edgeOwners.get(corner * 2 + 1)).toBe(occupancy.edges.get('v:4:1:2'));
    expect(index.flags[searchIndexCell(index, 5, 5)]).toBe(0);
  });

  test('adding a wire gives the index a full rebuild would give', () => {
    const second: Point[] = [
      { x: 2, y: 4 },
      { x: 2, y: 3 },
      { x: 2, y: 2 },
      { x: 2, y: 1 },
      { x: 2, y: 0 },
    ];
    const occupancy = buildOccupancy([{ points: wire, meta }]);
    const index = createSearchIndex(bounds, [], occupancy);
    const secondMeta = { from: 'c:out:0', to: 'd:in:0', key: 'k2' };
    occupancyAddWire(occupancy, second, secondMeta);
    searchIndexAddWire(index, occupancy, second);

    const rebuilt = createSearchIndex(bounds, [], occupancy);
    expect(Array.from(index.flags)).toEqual(Array.from(rebuilt.flags));
    expect(new Map(index.pointInfo)).toEqual(new Map(rebuilt.pointInfo));
    expect(new Map(index.edgeOwners)).toEqual(new Map(rebuilt.edgeOwners));
  });

  test('points and edges outside the bounds are left out', () => {
    const outside: Point[] = [
      { x: 6, y: 0 },
      { x: 7, y: 0 },
      { x: 8, y: 0 },
      { x: 9, y: 0 },
    ];
    const occupancy = buildOccupancy([{ points: outside, meta }]);
    const index = createSearchIndex(bounds, [], occupancy);
    expect(index.pointInfo.size).toBe(2);
    expect(index.flags[searchIndexCell(index, 6, 0)] & CELL_EDGE_H).toBe(CELL_EDGE_H);
    // The edge leaving the bounds from x = 7 has no cell to its right.
    expect(index.flags[searchIndexCell(index, 7, 0)] & CELL_EDGE_H).toBe(0);
  });

  test('searchIndexSetOccupancy replaces the wire part and keeps the obstacles', () => {
    const obstacles: Obstacle[] = [{ x0: 5, y0: 5, x1: 6, y1: 6, owner: 'blk' }];
    const index = createSearchIndex(bounds, obstacles, buildOccupancy([{ points: wire, meta }]));
    searchIndexSetOccupancy(index, buildOccupancy([]));
    expect(index.pointInfo.size).toBe(0);
    expect(index.edgeOwners.size).toBe(0);
    expect(index.flags.every((flag) => flag === 0)).toBe(true);
    expect(index.owner[searchIndexCell(index, 5, 5)]).toBe(index.ownerCodes.get('blk'));
  });
});
//=============================================================================
