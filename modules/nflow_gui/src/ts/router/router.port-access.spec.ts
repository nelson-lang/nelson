//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// A wire may not turn on the cell a port of another net is reached through.
//=============================================================================
/* eslint-disable @typescript-eslint/no-explicit-any */
import { computeWireRoutes } from './pathfinder.js';
import { evaluatePathCost } from './cost.js';
import {
  buildBlockOccupancyMap,
  buildObstacleNearMap,
  buildObstacleOwners,
  buildOccupancy,
  buildWireNearMap,
  pointKeyInt,
} from './grid.js';
import { RoutingConfig } from './types.js';
//=============================================================================
const settings = {
  incremental: false,
  fullOptimize: true,
  nearObstaclePenalty1: 2,
  nearObstaclePenalty2: 0,
  nearWirePenalty1: 3,
  nearWirePenalty2: 1,
  deterministic: true,
};
// Small adder with both inputs on its left side: its margin covers the cell in front of each,
// so (48, 18) and (48, 20) are the only ways in.
const adder = { x0: 49, y0: 17, x1: 53, y1: 21, owner: 's' };
const source = { id: 'a:out:0', x: 20, y: 20, dir: 'right' };
const inputs = [
  { id: 's:in:0', x: 50, y: 18, dir: 'left' },
  { id: 's:in:1', x: 50, y: 20, dir: 'left' },
];
//=============================================================================
function corners(points: Array<{ x: number; y: number }>) {
  return points
    .filter((p, i, a) => {
      if (i === 0 || i === a.length - 1) return true;
      const straight =
        (a[i - 1].x === p.x && p.x === a[i + 1].x) || (a[i - 1].y === p.y && p.y === a[i + 1].y);
      return !straight;
    })
    .map((p) => [p.x, p.y]);
}
//=============================================================================
function route(nodes: any[], connections: any[]) {
  return computeWireRoutes({ nodes, connections, obstacles: [adder] as any, settings });
}
//=============================================================================
// Unit steps along the corners of a path.
function densify(cornerList: number[][]) {
  const points = [{ x: cornerList[0][0], y: cornerList[0][1] }];
  for (const [x, y] of cornerList.slice(1)) {
    let last = points[points.length - 1];
    while (last.x !== x || last.y !== y) {
      last = { x: last.x + Math.sign(x - last.x), y: last.y + Math.sign(y - last.y) };
      points.push(last);
    }
  }
  return points;
}
//=============================================================================
describe('port access cell', () => {
  it('keeps the corner of another net off it, so both inputs are routed', () => {
    const res = route(
      [source, { id: 'b:out:0', x: 40, y: 8, dir: 'right' }, ...inputs],
      [
        { from: 'a:out:0', to: 's:in:0', key: 'k0' },
        { from: 'b:out:0', to: 's:in:1', key: 'k1' },
      ]
    );
    expect(res.failures).toHaveLength(0);
    expect(corners(res.wires.get('k0').points)).not.toContainEqual([48, 20]);
    expect(res.wires.get('k1').points.slice(-3)).toEqual([
      { x: 48, y: 20 },
      { x: 49, y: 20 },
      { x: 50, y: 20 },
    ]);
  });

  it('keeps it off the next cell out too when the block covers the front one', () => {
    // The wire into in:1 runs down through the cell in:0 is reached through: in:0 is then only
    // reached straight across it, from (47, 18).
    const res = computeWireRoutes({
      nodes: [
        ...inputs,
        { id: 'b1:out:0', x: 40, y: 27, dir: 'left' },
        { id: 'b2:out:0', x: 26, y: 11, dir: 'right' },
        { id: 'b3:out:0', x: 23, y: 9, dir: 'down' },
        { id: 't2:in:0', x: 45, y: 19, dir: 'right' },
      ],
      connections: [
        { from: 'b1:out:0', to: 's:in:0', key: 'k0' },
        { from: 'b2:out:0', to: 's:in:1', key: 'k1' },
        { from: 'b3:out:0', to: 't2:in:0', key: 'k2' },
      ],
      obstacles: [
        adder,
        { x0: 42, y0: 26, x1: 42, y1: 28, owner: 'b1' },
        { x0: 24, y0: 10, x1: 26, y1: 12, owner: 'b2' },
        { x0: 22, y0: 8, x1: 24, y1: 10, owner: 'b3' },
      ] as any,
      settings,
    });
    expect(res.failures).toHaveLength(0);
    expect(res.wires.get('k1').points).toContainEqual({ x: 48, y: 18 });
    expect(corners(res.wires.get('k2').points)).not.toContainEqual([47, 18]);
  });

  it('lets a wire of the same net turn there', () => {
    const res = route(
      [source, ...inputs],
      [
        { from: 'a:out:0', to: 's:in:0', key: 'k0' },
        { from: 'a:out:0', to: 's:in:1', key: 'k1' },
      ]
    );
    expect(res.failures).toHaveLength(0);
    expect(corners(res.wires.get('k0').points)).toEqual([
      [20, 20],
      [48, 20],
      [48, 18],
      [50, 18],
    ]);
  });

  it('is not reserved for a port without wire', () => {
    const res = route([source, ...inputs], [{ from: 'a:out:0', to: 's:in:0', key: 'k0' }]);
    expect(corners(res.wires.get('k0').points)).toContainEqual([48, 20]);
  });

  it('makes a previous route that turns there infeasible', () => {
    const bounds = { minX: 0, minY: 0, maxX: 70, maxY: 40 };
    const obstacleGrid = buildBlockOccupancyMap([adder]);
    const occupancy = buildOccupancy([]);
    const evaluate = (portAccess: Map<number, Array<string | number>> | null) =>
      evaluatePathCost(
        densify([
          [20, 20],
          [48, 20],
          [48, 18],
          [50, 18],
        ]),
        {
          obstacles: [adder],
          obstacleGrid,
          obstacleNearMap: buildObstacleNearMap(obstacleGrid, bounds),
          obstacleOwners: buildObstacleOwners([adder]),
          wireNearMap: buildWireNearMap(occupancy, bounds),
          occupancy,
          bounds,
          opts: RoutingConfig(settings) as any,
          meta: { from: 'a:out:0', to: 's:in:0', key: 'k0' },
          portAccess,
        }
      ).feasible;
    const key = pointKeyInt(48, 20);
    expect(evaluate(null)).toBe(true);
    expect(evaluate(new Map([[key, ['s:in:1', 'b:out:0']]]))).toBe(false);
    expect(evaluate(new Map([[key, ['s:in:1', 'a:out:0']]]))).toBe(true);
  });
});
//=============================================================================
