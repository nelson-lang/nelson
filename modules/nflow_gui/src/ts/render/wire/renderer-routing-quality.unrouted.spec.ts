//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Wires the router left without a route are drawn from their current ports.
//=============================================================================
/* eslint-disable @typescript-eslint/no-explicit-any */
import { makeRoutingQualityHandlers, routeUnroutedFromPorts } from './renderer-routing-quality.js';
//=============================================================================
const straight = [
  { x: 0, y: 0 },
  { x: 50, y: 0 },
];
const around = [
  { x: 0, y: 0 },
  { x: 0, y: 30 },
  { x: 50, y: 30 },
  { x: 50, y: 0 },
];
//=============================================================================
describe('routeUnroutedFromPorts', () => {
  test('gives the block-aware path to a connection without points', () => {
    const conn: any = { points: [] };
    routeUnroutedFromPorts(new Map([[conn, '']]), {
      buildBlockAwareFallbackFromPorts: () => around,
      buildFallbackPathFromPorts: () => straight,
    });
    expect(conn.points).toBe(around);
  });

  test('falls back to the plain path when no block-aware path exists', () => {
    const conn: any = {};
    routeUnroutedFromPorts(new Map([[conn, '']]), {
      buildBlockAwareFallbackFromPorts: () => null,
      buildFallbackPathFromPorts: () => straight,
    });
    expect(conn.points).toBe(straight);
  });

  test('leaves a routed connection untouched', () => {
    const points = [
      { x: 5, y: 5 },
      { x: 25, y: 5 },
    ];
    const conn: any = { points };
    const build = vi.fn(() => around);
    routeUnroutedFromPorts(new Map([[conn, 'M 5 5 L 25 5']]), {
      buildBlockAwareFallbackFromPorts: build,
      buildFallbackPathFromPorts: build,
    });
    expect(conn.points).toBe(points);
    expect(build).not.toHaveBeenCalled();
  });

  test('ignores an unusable fallback, a missing map and missing helpers', () => {
    const conn: any = { points: [] };
    routeUnroutedFromPorts(new Map([[conn, '']]), {
      buildBlockAwareFallbackFromPorts: () => [{ x: 1, y: 1 }],
    });
    expect(conn.points).toEqual([]);
    routeUnroutedFromPorts(new Map([[conn, '']]), {});
    expect(conn.points).toEqual([]);
    expect(() => routeUnroutedFromPorts(null, {})).not.toThrow();
  });
});
//=============================================================================
describe('forceFullRoute without the native router', () => {
  function makeCtx(points: any[]) {
    const A = {
      id: 'A',
      x: 0,
      y: 0,
      width: 40,
      height: 40,
      rotation: 0,
      ports: [{ type: 'out', index: 0, x: 40, y: 20 }],
    };
    const B = {
      id: 'B',
      x: 200,
      y: 100,
      width: 40,
      height: 40,
      rotation: 0,
      ports: [{ type: 'in', index: 0, x: 0, y: 20 }],
    };
    const conn: any = { from: 'A', to: 'B', fromIndex: 0, toIndex: 0, points };
    const seenByApply: any[] = [];
    const ctx: any = {
      state: {
        blocks: new Map([
          ['A', A],
          ['B', B],
        ]),
        connections: [conn],
        dirtyBlocks: new Set(['A']),
        dirtyConnections: new Set([conn]),
        routingDirty: true,
      },
      svg: null,
      routeHelpers: { routeAllInWorker: () => Promise.reject(new Error('no native router')) },
      buildBlockAwareFallbackFromPorts: vi.fn(() => around),
      buildFallbackPathFromPorts: vi.fn(() => straight),
      applyWirePaths: vi.fn(() => seenByApply.push(conn.points)),
    };
    return { ctx, conn, seenByApply };
  }

  test('a wire left unrouted gets a path from its ports, not its old points', async () => {
    // Points from before the blocks moved; a zero budget routes nothing.
    const { ctx, conn, seenByApply } = makeCtx([
      { x: 340, y: 520 },
      { x: 400, y: 520 },
      { x: 400, y: 620 },
      { x: 500, y: 620 },
    ]);
    await makeRoutingQualityHandlers(ctx).forceFullRoute(0);
    expect(ctx.applyWirePaths).toHaveBeenCalledTimes(1);
    expect(seenByApply[0]).toBe(around);
    expect(conn.points).toBe(around);
    expect(ctx.state.routingDirty).toBe(false);
    expect(ctx.state.dirtyBlocks.size).toBe(0);
  });

  test('a routed wire keeps the route of the router', async () => {
    const { ctx, conn } = makeCtx([]);
    await makeRoutingQualityHandlers(ctx).forceFullRoute(4000);
    expect(ctx.buildBlockAwareFallbackFromPorts).not.toHaveBeenCalled();
    expect(ctx.buildFallbackPathFromPorts).not.toHaveBeenCalled();
    expect(conn.points[0]).toEqual({ x: 40, y: 20 });
    expect(conn.points[conn.points.length - 1]).toEqual({ x: 200, y: 120 });
  });
});
//=============================================================================
