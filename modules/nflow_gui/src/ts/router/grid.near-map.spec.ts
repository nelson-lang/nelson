//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { buildBlockOccupancyMap, buildObstacleNearMap, cellIndex, obstacleNear } from './grid.js';
import type { Bounds, Obstacle } from './grid.js';
//=============================================================================
// The map is filled from the obstacle cells; obstacleNear asks cell by cell.
function expectSameAsObstacleNear(obstacles: Obstacle[], bounds: Bounds) {
  const grid = buildBlockOccupancyMap(obstacles) as Set<number>;
  const map = buildObstacleNearMap(grid, bounds) as Uint8Array;
  const width = bounds.maxX - bounds.minX + 1;
  expect(map.length).toBe(width * (bounds.maxY - bounds.minY + 1));
  for (let y = bounds.minY; y <= bounds.maxY; y += 1) {
    for (let x = bounds.minX; x <= bounds.maxX; x += 1) {
      const near = obstacleNear({ x, y }, grid);
      const expected = near.obs1 ? 1 : near.obs2 ? 2 : 0;
      const got = map[cellIndex(x, y, bounds.minX, bounds.minY, width)];
      if (got !== expected) throw new Error(`cell ${x},${y}: got ${got}, expected ${expected}`);
    }
  }
}
//=============================================================================
describe('buildObstacleNearMap', () => {
  test('returns null without obstacles or without bounds', () => {
    expect(buildObstacleNearMap(null, { minX: 0, minY: 0, maxX: 3, maxY: 3 })).toBeNull();
    expect(buildObstacleNearMap(new Set([1]), null)).toBeNull();
  });

  test('gives every cell the code obstacleNear gives it', () => {
    expectSameAsObstacleNear(
      [
        { x0: 5, y0: 4, x1: 5, y1: 4 },
        { x0: 8, y0: 0, x1: 12, y1: 2 },
        { x0: 14, y0: 6, x1: 15, y1: 11 },
        { x0: 9, y0: 6, x1: 10, y1: 7 },
      ],
      { minX: 0, minY: 0, maxX: 20, maxY: 14 }
    );
  });

  test('handles negative coordinates and obstacles crossing or outside the bounds', () => {
    expectSameAsObstacleNear(
      [
        { x0: -6, y0: -5, x1: -3, y1: -1 },
        { x0: -1, y0: 2, x1: 3, y1: 3 },
        { x0: 7, y0: 5, x1: 12, y1: 9 },
        { x0: 20, y0: 20, x1: 21, y1: 21 },
        { x0: 9, y0: -9, x1: 9, y1: -4 },
      ],
      { minX: -4, minY: -3, maxX: 8, maxY: 6 }
    );
  });
});
//=============================================================================
