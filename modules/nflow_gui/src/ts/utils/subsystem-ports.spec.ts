//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
/** @jest-environment node */
/* eslint-disable @typescript-eslint/no-explicit-any */
let ports: any;
beforeEach(async () => {
  ports = await import('../../../dist/utils/subsystem-ports.js');
});
//=============================================================================
test('collectPortBlocks filters by type and sorts the blocks without Port by y,x,id', () => {
  const blocks = [
    { id: 'b3', type: FieldNames.kInportType, params: { name: 'C' }, x: 5, y: 20 },
    { id: 'b1', type: FieldNames.kInportType, params: { name: 'A' }, x: 1, y: 10 },
    { id: 'b2', type: FieldNames.kInportType, params: { name: 'B' }, x: 2, y: 10 },
    { id: 'b4', type: FieldNames.kOutportType, params: {}, x: 0, y: 0 },
    { id: 'b5', type: FieldNames.kFromType, params: { GotoTag: 'A' }, x: 0, y: 0 },
  ];
  const res = ports.collectPortBlocks(blocks, FieldNames.kInportType);
  expect(res).toEqual([
    { id: 'b1', name: 'A' },
    { id: 'b2', name: 'B' },
    { id: 'b3', name: 'C' },
  ]);
});
//=============================================================================
test('a port is named by params.name, else by its id', () => {
  const blocks = [
    { id: 'u', type: FieldNames.kInportType, params: { Port: 1 } },
    { id: 'v', type: FieldNames.kInportType, params: { Port: 2, name: 'speed' } },
  ];
  expect(ports.collectPortBlocks(blocks, FieldNames.kInportType)).toEqual([
    { id: 'u', name: 'u' },
    { id: 'v', name: 'speed' },
  ]);
});
//=============================================================================
test('stabilizePortOrder preserves previous order when ids match', () => {
  const prev = [
    { id: 'a', name: 'A' },
    { id: 'b', name: 'B' },
  ];
  const next = [
    { id: 'b', name: 'B' },
    { id: 'a', name: 'A' },
  ];
  const out = ports.stabilizePortOrder(next, prev);
  expect(out.map((p: any) => p.id)).toEqual(['a', 'b']);
});
//=============================================================================
test('stabilizePortOrder returns next when sets differ', () => {
  const prev = [{ id: 'a' }];
  const next = [{ id: 'b' }];
  const out = ports.stabilizePortOrder(next, prev);
  expect(out).toEqual([{ id: 'b', name: 'b' }]);
});
//=============================================================================
test('portsChanged detects differences', () => {
  const a = [
    { id: 'x', name: 'X' },
    { id: 'y', name: 'Y' },
  ];
  const b = [
    { id: 'x', name: 'X' },
    { id: 'y', name: 'Y' },
  ];
  expect(ports.portsChanged(a, b)).toBe(false);
  const c = [{ id: 'x', name: 'X' }];
  expect(ports.portsChanged(a, c)).toBe(true);
  const d = [
    { id: 'x', name: 'Z' },
    { id: 'y', name: 'Y' },
  ];
  expect(ports.portsChanged(a, d)).toBe(true);
});
//=============================================================================
describe('type contracts', () => {
  test('collectPortBlocks returns array of objects with id and name', () => {
    const out = ports.collectPortBlocks([], FieldNames.kInportType);
    expect(Array.isArray(out)).toBe(true);
    out.forEach((p: any) => {
      expect(typeof p).toBe('object');
      if (p != null) {
        expect(typeof p.id === 'string' || typeof p.id === 'number').toBe(true);
      }
    });
  });
  test('stabilizePortOrder preserves array shape and portsChanged returns boolean', () => {
    expect(Array.isArray(ports.stabilizePortOrder([], []))).toBe(true);
    expect(typeof ports.portsChanged([], [])).toBe('boolean');
  });
});
//=============================================================================
export {};
//=============================================================================
test('collectPortBlocks follows Port before the position', () => {
  const blocks = [
    { id: 'top', type: FieldNames.kInportType, params: { Port: 2 }, x: 0, y: 0 },
    { id: 'low', type: FieldNames.kInportType, params: { Port: 1 }, x: 0, y: 99 },
    { id: 'new', type: FieldNames.kInportType, params: {}, x: 0, y: -5 },
  ];
  const res = ports.collectPortBlocks(blocks, FieldNames.kInportType);
  expect(res.map((p: any) => p.id)).toEqual(['low', 'top', 'new']);
});
//=============================================================================
test('renumberPortBlocks writes the shown order as Port 1..N', () => {
  const blocks = [
    { id: 'b', type: FieldNames.kOutportType, params: {}, x: 0, y: 20 },
    { id: 'a', type: FieldNames.kOutportType, params: {}, x: 0, y: 10 },
    { id: 'g', type: FieldNames.kGotoType, params: { GotoTag: 'g' }, x: 0, y: 0 },
  ];
  ports.renumberPortBlocks(blocks, FieldNames.kOutportType);
  expect(blocks.map((b: any) => b.params.Port)).toEqual([2, 1, undefined]);
});
//=============================================================================
test('renumberPortBlocks closes the gaps and keeps the order', () => {
  const blocks = [
    { id: 'c', type: FieldNames.kInportType, params: { Port: 7 } },
    { id: 'a', type: FieldNames.kInportType, params: { Port: 2 } },
    { id: 'b', type: FieldNames.kInportType, params: { Port: 4 } },
  ];
  ports.renumberPortBlocks(blocks, FieldNames.kInportType);
  expect(blocks.map((b: any) => [b.id, b.params.Port])).toEqual([
    ['c', 3],
    ['a', 1],
    ['b', 2],
  ]);
});
//=============================================================================
test('nextPortNumber is one past the largest Port of the type', () => {
  const blocks = [
    { id: 'a', type: FieldNames.kInportType, params: { Port: 1 } },
    { id: 'b', type: FieldNames.kInportType, params: { Port: 3 } },
    { id: 'c', type: FieldNames.kOutportType, params: { Port: 9 } },
  ];
  expect(ports.nextPortNumber(blocks, FieldNames.kInportType)).toBe(4);
  expect(ports.nextPortNumber(blocks, FieldNames.kOutportType)).toBe(10);
  expect(ports.nextPortNumber([], FieldNames.kInportType)).toBe(1);
});
//=============================================================================
test('movePortBlock moves a port to a position and renumbers its level', () => {
  const blocks = [
    { id: 'a', type: FieldNames.kInportType, params: { Port: 1 } },
    { id: 'b', type: FieldNames.kInportType, params: { Port: 2 } },
    { id: 'c', type: FieldNames.kInportType, params: { Port: 3 } },
  ];
  // The inspector sets c to Port 1: a and b shift down.
  blocks[2].params.Port = 1;
  ports.movePortBlock(blocks, blocks[2], 1);
  expect(blocks.map((b: any) => [b.id, b.params.Port])).toEqual([
    ['a', 2],
    ['b', 3],
    ['c', 1],
  ]);
  // Out of range: last.
  ports.movePortBlock(blocks, blocks[2], 99);
  expect(blocks.map((b: any) => b.params.Port)).toEqual([1, 2, 3]);
});
//=============================================================================
test('subsystemPorts gives the ports of the inner level of a SubSystem', () => {
  const block = {
    type: FieldNames.kSubSystemType,
    params: {
      subsystem: {
        blocks: [
          { id: 'y', type: FieldNames.kOutportType, params: { Port: 1 } },
          { id: 'u2', type: FieldNames.kInportType, params: { Port: 2, name: 'b' } },
          { id: 'u1', type: FieldNames.kInportType, params: { Port: 1, name: 'a' } },
        ],
        connections: [],
      },
    },
  };
  expect(ports.subsystemPorts(block)).toEqual({
    inputs: [
      { id: 'u1', name: 'a' },
      { id: 'u2', name: 'b' },
    ],
    outputs: [{ id: 'y', name: 'y' }],
  });
  expect(ports.subsystemPorts({ type: FieldNames.kSubSystemType, params: {} })).toEqual({
    inputs: [],
    outputs: [],
  });
});
//=============================================================================
