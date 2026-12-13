//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Time budget of a routing pass: a wire that cannot be routed must not take the
// time of the wires routed after it.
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
} from './grid.js';
import { RoutingConfig } from './types.js';
//=============================================================================
const baseSettings = {
  incremental: false,
  fullOptimize: true,
  nearObstaclePenalty1: 2,
  nearObstaclePenalty2: 0,
  nearWirePenalty1: 3,
  nearWirePenalty2: 1,
};
//=============================================================================
// The input port of block `b` faces left at (20, 10); the cell in front of it is
// walled in by a foreign block, so no wire can reach it. The wire c -> d is
// shorter, hence routed after the sealed one.
const sealedNodes = [
  { id: 'a:out:0', x: 0, y: 10, dir: 'right' },
  { id: 'b:in:0', x: 20, y: 10, dir: 'left' },
  { id: 'c:out:0', x: 0, y: 20, dir: 'right' },
  { id: 'd:in:0', x: 10, y: 20, dir: 'left' },
];
const sealedConnections = [
  { from: 'a:out:0', to: 'b:in:0', key: 'sealed' },
  { from: 'c:out:0', to: 'd:in:0', key: 'free' },
];
const sealedObstacles = [
  { x0: 20, y0: 8, x1: 24, y1: 12, owner: 'b' },
  { x0: 18, y0: 9, x1: 18, y1: 11, owner: 'wall' },
  { x0: 19, y0: 9, x1: 19, y1: 9, owner: 'wall' },
  { x0: 19, y0: 11, x1: 19, y1: 11, owner: 'wall' },
  // Far block: makes the routing bounds some 550 000 cells wide.
  { x0: 700, y0: 700, x1: 701, y1: 701, owner: 'far' },
];
//=============================================================================
function routeSealed(settings: any) {
  return computeWireRoutes({
    nodes: sealedNodes as any,
    connections: sealedConnections as any,
    obstacles: sealedObstacles as any,
    settings: { ...baseSettings, ...settings },
  });
}
//=============================================================================
describe('sealed port', () => {
  it('fails at once with no_path and leaves the other wires their time', () => {
    const res = routeSealed({ deterministic: false, maxTimeMs: 4000 });
    expect(res.wires.has('sealed')).toBe(false);
    expect(res.failures).toHaveLength(1);
    expect(res.failures[0]).toMatchObject({ key: 'sealed', reason: 'no_path' });
    const free = res.wires.get('free');
    expect(free.points[0]).toEqual({ x: 0, y: 20 });
    expect(free.points[free.points.length - 1]).toEqual({ x: 10, y: 20 });
    expect(res.cost.failed).toBe(1);
    // A search of the whole bounds would take the budget; the check takes none.
    expect(res.durationMs).toBeLessThan(2000);
  });

  it('is reported the same way without a clock', () => {
    const res = routeSealed({ deterministic: true });
    expect(res.failures).toHaveLength(1);
    expect(res.failures[0]).toMatchObject({ key: 'sealed', reason: 'no_path' });
    expect(res.wires.get('free').points).toHaveLength(11);
  });

  it('routes the wire once the wall has a gap', () => {
    const res = computeWireRoutes({
      nodes: sealedNodes as any,
      connections: sealedConnections as any,
      obstacles: sealedObstacles.filter((o) => !(o.x0 === 19 && o.y0 === 9)) as any,
      settings: { ...baseSettings, deterministic: true },
    });
    expect(res.failures).toHaveLength(0);
    const sealed = res.wires.get('sealed');
    expect(sealed.points[0]).toEqual({ x: 0, y: 10 });
    expect(sealed.points[sealed.points.length - 1]).toEqual({ x: 20, y: 10 });
    // The only way in is from above the port.
    expect(sealed.points.some((p: any) => p.x === 19 && p.y === 9)).toBe(true);
  });
});
//=============================================================================
describe('time budget', () => {
  // A row of independent short wires.
  const count = 30;
  const nodes: any[] = [];
  const connections: any[] = [];
  for (let i = 0; i < count; i += 1) {
    nodes.push({ id: `s${i}:out:0`, x: 0, y: i * 6, dir: 'right' });
    nodes.push({ id: `t${i}:in:0`, x: 30, y: i * 6 + 2, dir: 'left' });
    connections.push({ from: `s${i}:out:0`, to: `t${i}:in:0`, key: `w${i}` });
  }

  it('reports every wire it had no time for as a timeout failure', () => {
    const res = computeWireRoutes({
      nodes,
      connections,
      settings: { ...baseSettings, deterministic: false, maxTimeMs: 0 },
    });
    expect(res.wires.size + res.failures.length).toBe(count);
    expect(res.failures.length).toBeGreaterThan(0);
    for (const failure of res.failures) expect(failure.reason).toBe('timeout');
    expect(res.cost.failed).toBe(res.failures.length);
  });

  it('routes all the wires when the budget is ample', () => {
    const res = computeWireRoutes({
      nodes,
      connections,
      settings: { ...baseSettings, deterministic: false, maxTimeMs: 4000 },
    });
    expect(res.failures).toHaveLength(0);
    expect(res.wires.size).toBe(count);
  });

  it('gives the same routes with a clock as without', () => {
    const timed = computeWireRoutes({
      nodes,
      connections,
      settings: { ...baseSettings, deterministic: false, maxTimeMs: 4000 },
    });
    const untimed = computeWireRoutes({
      nodes,
      connections,
      settings: { ...baseSettings, deterministic: true },
    });
    for (const conn of connections) {
      expect(timed.wires.get(conn.key).points).toEqual(untimed.wires.get(conn.key).points);
    }
  });
});
//=============================================================================
describe('search cost', () => {
  // Three wires crossing a column of blocks: turns, block proximity and hops.
  const nodes = [
    { id: 'a:out:0', x: 0, y: 0, dir: 'right' },
    { id: 'b:in:0', x: 24, y: 12, dir: 'left' },
    { id: 'c:out:0', x: 0, y: 12, dir: 'right' },
    { id: 'd:in:0', x: 24, y: 0, dir: 'left' },
    { id: 'e:out:0', x: 12, y: -6, dir: 'down' },
    { id: 'f:in:0', x: 12, y: 18, dir: 'up' },
  ];
  const connections = [
    { from: 'a:out:0', to: 'b:in:0', key: 'k1' },
    { from: 'c:out:0', to: 'd:in:0', key: 'k2' },
    { from: 'e:out:0', to: 'f:in:0', key: 'k3' },
  ];
  const obstacles = [
    { x0: 6, y0: 4, x1: 8, y1: 8, owner: 'm' },
    { x0: 16, y0: 4, x1: 18, y1: 8, owner: 'n' },
  ];

  it('is the cost evaluatePathCost gives the route in the same environment', () => {
    const settings = { ...baseSettings, deterministic: true, refineIterations: 0 };
    const res = computeWireRoutes({
      nodes: nodes as any,
      connections: connections as any,
      obstacles: obstacles as any,
      settings,
    });
    expect(res.failures).toHaveLength(0);
    // Same order as the pass: longest first, then by key.
    const order = ['k1', 'k2', 'k3'].sort((ka, kb) => {
      const score = (key: string) => {
        const conn = connections.find((c) => c.key === key) as any;
        const from = nodes.find((n) => n.id === conn.from) as any;
        const to = nodes.find((n) => n.id === conn.to) as any;
        return Math.abs(from.x - to.x) + Math.abs(from.y - to.y);
      };
      return score(kb) - score(ka) || (ka < kb ? -1 : 1);
    });
    const bounds = { minX: -20, minY: -26, maxX: 44, maxY: 38 };
    const obstacleGrid = buildBlockOccupancyMap(obstacles);
    const landed: any[] = [];
    for (const key of order) {
      const conn = connections.find((c) => c.key === key) as any;
      const occupancy = buildOccupancy(landed);
      const meta = { from: conn.from, to: conn.to, key };
      const replay = evaluatePathCost(res.wires.get(key).points, {
        obstacles,
        obstacleGrid,
        obstacleNearMap: buildObstacleNearMap(obstacleGrid, bounds),
        obstacleOwners: buildObstacleOwners(obstacles),
        wireNearMap: buildWireNearMap(occupancy, bounds),
        occupancy,
        bounds,
        opts: RoutingConfig(settings),
        meta,
      } as any);
      expect(replay.feasible).toBe(true);
      expect(res.wires.get(key).cost.total).toBeCloseTo(replay.cost.total, 9);
      expect(res.wires.get(key).cost.hops).toBe(replay.cost.hops);
      landed.push({ points: res.wires.get(key).points, meta });
    }
  });
});
//=============================================================================
