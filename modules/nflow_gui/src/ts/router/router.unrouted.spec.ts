//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// A connection the router could not route: its previous points are kept only
// while they still join its two ports.
//=============================================================================
/* eslint-disable @typescript-eslint/no-explicit-any */
import { applyRouter2Result } from './post-process.js';
//=============================================================================
function makeState(points: any[]) {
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
  const state: any = {
    blocks: new Map([
      ['A', A],
      ['B', B],
    ]),
    connections: [conn],
  };
  return { state, conn };
}
const noRoute = { wires: new Map() };
//=============================================================================
describe('applyRouter2Result on an unrouted connection', () => {
  test('drops points left from before its blocks moved', () => {
    // Both ends are where the ports were before the move.
    const { state, conn } = makeState([
      { x: 340, y: 520 },
      { x: 400, y: 520 },
      { x: 400, y: 620 },
      { x: 500, y: 620 },
    ]);
    const out = applyRouter2Result(state, [{ key: 'k', __ref: conn }], noRoute);
    expect(conn.points).toEqual([]);
    expect(out.get(conn)).toBe('');
  });

  test('drops points when only one end left its port', () => {
    const { state, conn } = makeState([
      { x: 40, y: 20 },
      { x: 120, y: 20 },
      { x: 120, y: 300 },
      { x: 500, y: 300 },
    ]);
    applyRouter2Result(state, [{ key: 'k', __ref: conn }], noRoute);
    expect(conn.points).toEqual([]);
  });

  test('keeps points that still join the two ports', () => {
    const points = [
      { x: 40, y: 20 },
      { x: 120, y: 20 },
      { x: 120, y: 120 },
      { x: 200, y: 120 },
    ];
    const { state, conn } = makeState(points.map((p) => ({ ...p })));
    const out = applyRouter2Result(state, [{ key: 'k', __ref: conn }], noRoute);
    expect(conn.points).toEqual(points);
    expect(String(out.get(conn)).startsWith('M ')).toBe(true);
  });

  test('accepts ends less than one grid cell away from the ports', () => {
    const points = [
      { x: 44, y: 20 },
      { x: 120, y: 20 },
      { x: 120, y: 120 },
      { x: 196, y: 120 },
    ];
    const { state, conn } = makeState(points.map((p) => ({ ...p })));
    applyRouter2Result(state, [{ key: 'k', __ref: conn }], noRoute);
    expect(conn.points).toEqual(points);
  });

  test('keeps the points when a block or a port is unknown', () => {
    const points = [
      { x: 340, y: 520 },
      { x: 500, y: 520 },
    ];
    const { state, conn } = makeState(points.map((p) => ({ ...p })));
    state.blocks.delete('B');
    applyRouter2Result(state, [{ key: 'k', __ref: conn }], noRoute);
    expect(conn.points).toEqual(points);
  });

  test('keeps a pinned shape even when its ends left the ports', () => {
    const points = [
      { x: 340, y: 520 },
      { x: 400, y: 520, pin: true },
      { x: 400, y: 620 },
      { x: 500, y: 620 },
    ];
    const { state, conn } = makeState(points.map((p) => ({ ...p })));
    applyRouter2Result(state, [{ key: 'k', __ref: conn }], noRoute);
    expect(conn.points).toEqual(points);
  });

  test('a routed connection is written as before', () => {
    const { state, conn } = makeState([
      { x: 340, y: 520 },
      { x: 500, y: 620 },
    ]);
    const wires = new Map([
      [
        'k',
        {
          points: [
            { x: 4, y: 2 },
            { x: 12, y: 2 },
            { x: 12, y: 12 },
            { x: 20, y: 12 },
          ],
        },
      ],
    ]);
    applyRouter2Result(state, [{ key: 'k', __ref: conn }], { wires } as any);
    expect(conn.points[0]).toEqual({ x: 40, y: 20 });
    expect(conn.points[conn.points.length - 1]).toEqual({ x: 200, y: 120 });
  });
});
//=============================================================================
