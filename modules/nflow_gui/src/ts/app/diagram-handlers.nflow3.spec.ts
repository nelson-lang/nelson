//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// nflow-3 loading: the start time is read (0 when the file has none) and the root
// keys and metadata entries the editor does not manage are kept for the save.
//=============================================================================
import { vi } from 'vitest';
vi.doMock('./library-loader', () => ({ getMissingBlockTypes: () => [] }));
const dh = await import('./diagram-handlers');
const fo = await import('./file-operations');
const stateMod = await import('./state');
const state = stateMod.state;
//=============================================================================
beforeEach(() => {
  document.body.innerHTML = '<input id="startTimeInput" value="0" />';
  state.blocks.clear();
  state.connections = [] as any;
  state.subsystemStack = [] as any;
  dh.setRendererRef({
    current: {
      createBlock: () => ({ id: 'x' }),
      createConnection: () => null,
      getLastConnectionError: () => null,
    },
  } as any);
});
//=============================================================================
test('an nflow-3 model keeps its start time and unmanaged keys through load and save', async () => {
  await dh.loadDiagram({
    format: 'nflow-3',
    name: 'm',
    startTime: 1.25,
    enumTypes: [{ name: 'Mode', literals: ['on', 'off'] }],
    metadata: { author: 'a', ssp: { variant: 'SystemStructure.ssd' } },
    blocks: [],
    connections: [],
  });
  expect(state.startTime).toBe(1.25);
  expect((document.getElementById('startTimeInput') as HTMLInputElement).value).toBe('1.25');
  expect(state.extraRootFields).toEqual({ enumTypes: [{ name: 'Mode', literals: ['on', 'off'] }] });
  expect(state.extraMetadata).toEqual({ ssp: { variant: 'SystemStructure.ssd' } });
  const out = fo.serializeDiagram(state) as any;
  expect(out.format).toBe('nflow-3');
  expect(out.startTime).toBe(1.25);
  expect(out.enumTypes).toEqual([{ name: 'Mode', literals: ['on', 'off'] }]);
  expect(out.metadata.ssp).toEqual({ variant: 'SystemStructure.ssd' });
});
//=============================================================================
test('a model without start time loads with a start time of 0 and saves as nflow-3', async () => {
  await dh.loadDiagram({ format: 'nflow-3', name: 'm0', blocks: [], connections: [] });
  expect(state.startTime).toBe(0);
  expect(state.extraRootFields).toEqual({});
  const out = fo.serializeDiagram(state) as any;
  expect(out.format).toBe('nflow-3');
  expect(out.startTime).toBe(0);
});
//=============================================================================
test('collectExtraFields ignores managed keys and non-object sources', () => {
  const managed = new Set(['a']);
  expect(dh.collectExtraFields({ a: 1, b: { c: 2 } }, managed)).toEqual({ b: { c: 2 } });
  expect(dh.collectExtraFields(undefined, managed)).toEqual({});
  expect(dh.collectExtraFields([1, 2], managed)).toEqual({});
});
//=============================================================================
test('a load then save keeps the unmanaged keys of blocks and connections', async () => {
  dh.setRendererRef({
    current: {
      createBlock: (type: string, x: number, y: number, opts: any) => {
        const block = { id: opts.id, type, x, y, rotation: opts.rotation, params: opts.params };
        (block as any).inputs = 1;
        (block as any).outputs = 1;
        state.blocks.set(opts.id, block as any);
        return block;
      },
      createConnection: (from: any, to: any, toIndex: number, fromIndex: number) => {
        const conn = { from, to, toIndex, fromIndex };
        (state.connections as any).push(conn);
        return conn;
      },
      getLastConnectionError: () => null,
    },
  } as any);
  await dh.loadDiagram({
    format: 'nflow-3',
    name: 'm',
    metadata: { author: 'a', slx: { source: 'model.slx', version: '10.4' } },
    blocks: [
      {
        id: 'k',
        type: 'Constant',
        x: 10,
        y: 20,
        rotation: 0,
        params: { value: 2, slxType: 'Constant' },
        outputs: 3,
        note: { by: 'tool' },
      },
      { id: 'g', type: 'Gain', x: 100, y: 20, rotation: 0, params: { gain: 3 } },
    ],
    connections: [
      {
        from: 'k',
        to: 'g',
        fromIndex: 0,
        toIndex: 0,
        label: 'u',
        points: [
          [10, 20],
          [100, 20],
        ],
        signal: { logged: true },
      },
    ],
  });
  const out = fo.serializeDiagram(state) as any;
  expect(out.metadata.slx).toEqual({ source: 'model.slx', version: '10.4' });
  const k = out.blocks.find((b: any) => b.id === 'k');
  expect(k.params.slxType).toBe('Constant');
  expect(k.note).toEqual({ by: 'tool' });
  // A loaded port count is written with the block's current value.
  expect(k.outputs).toBe(1);
  expect(k.inputs).toBeUndefined();
  const g = out.blocks.find((b: any) => b.id === 'g');
  expect(Object.keys(g).sort()).toEqual(['id', 'params', 'rotation', 'type', 'x', 'y']);
  expect(out.connections).toHaveLength(1);
  expect(out.connections[0].label).toBe('u');
  expect(out.connections[0].signal).toEqual({ logged: true });
  // The managed keys win over a stale copy in extraFields.
  (state.connections as any)[0].extraFields.from = 'stale';
  expect((fo.serializeDiagram(state) as any).connections[0].from).toBe('k');
});
//=============================================================================
