//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, test } from 'vitest';
import {
  sanitizeFilename,
  sanitizeParamsForSave,
  parseDiagram,
  migrateDiagram,
  serializeBlock,
  serializeConnection,
  serializeDiagram,
  serializeDiagramForSave,
  commitSerializedSaveMetadata,
  serializeNBlock,
} from './file-operations.js';
import { state } from './state';
//=============================================================================
describe('file-operations utilities', () => {
  test('sanitizeFilename replaces unsafe chars', () => {
    expect(sanitizeFilename('My File.nflow')).toBe('My_File_nflow');
    expect(sanitizeFilename('   ')).toBe('nflow');
    expect(sanitizeFilename(null)).toBe('nflow');
  });

  test('sanitizeParamsForSave strips empty _visible entries and keeps truthy', () => {
    const params = {
      _visible: {
        '{}': true,
        a: false,
        b: 1,
        c: null,
      },
      other: 'x',
    };
    const out = sanitizeParamsForSave(params);
    expect(out).toHaveProperty('other', 'x');
    expect(out).not.toHaveProperty('_visible');
  });

  test('parseDiagram uses JSON for .nflow filenames', () => {
    const jsonText = JSON.stringify({ x: 1 });
    expect(parseDiagram(jsonText, 'file.nflow')).toEqual({ x: 1 });
  });

  test('parseDiagram preserves signed block coordinates', () => {
    const jsonText = JSON.stringify({
      blocks: [{ id: 'src', type: 'Sin', x: -40, y: -20 }],
      connections: [],
    });
    const parsed = parseDiagram(jsonText, 'signed.nflow') as any;
    expect(parsed.blocks[0].x).toBe(-40);
    expect(parsed.blocks[0].y).toBe(-20);
  });

  test('parseDiagram treats .nblock as JSON', () => {
    const jsonText = JSON.stringify({ a: 2 });
    expect(parseDiagram(jsonText, 'file.nblock')).toEqual({ a: 2 });
  });

  test('parseDiagram reads the nflow-3 and nblock-2 formats as they are', () => {
    expect(parseDiagram(JSON.stringify({ format: 'nflow-3', blocks: [] }), 'a.nflow')).toEqual({
      format: 'nflow-3',
      blocks: [],
    });
    expect(parseDiagram(JSON.stringify({ format: 'nblock-2', blocks: [] }), 'a.nblock')).toEqual({
      format: 'nblock-2',
      blocks: [],
    });
    // nflow-3 values and type names are not converted: the sine Frequency is
    // in rad/s, and a former type name stays (the engine names the new one).
    const v3 = parseDiagram(
      JSON.stringify({
        format: 'nflow-3',
        blocks: [
          { id: 's', type: 'Sin', params: { Frequency: 3 } },
          { id: 'g', type: 'gain' },
        ],
      }),
      'a.nflow'
    ) as { blocks: Array<{ type: string; params?: { Frequency: number } }> };
    expect(v3.blocks[0].params?.Frequency).toBe(3);
    expect(v3.blocks[1].type).toBe('gain');
  });

  test('parseDiagram reads a document without format as nflow-3', () => {
    const doc = { blocks: [{ id: 's', type: 'Sin', params: { Frequency: 1 } }] };
    expect(parseDiagram(JSON.stringify(doc), 'a.nflow')).toEqual(doc);
  });

  test('parseDiagram refuses the development formats', () => {
    for (const format of ['nflow-1', 'nflow-2', 'nblock-1']) {
      const jsonText = JSON.stringify({ format, blocks: [] });
      expect(() => parseDiagram(jsonText, 'old.nflow')).toThrow(
        `Format '${format}' is no longer read: NFlow reads nflow-3 files.`
      );
    }
  });

  test('parseDiagram rejects a newer/unknown format with a clear error', () => {
    const jsonText = JSON.stringify({ format: 'nflow-4', blocks: [] });
    expect(() => parseDiagram(jsonText, 'future.nflow')).toThrow(
      /Format 'nflow-4' is not read by this version of NFlow.*probably written by a newer version/
    );
    expect(() => parseDiagram(JSON.stringify({ format: 3, blocks: [] }), 'a.nflow')).toThrow(
      /Format '3' is not read/
    );
  });

  test('migrateDiagram leaves a current document unchanged', () => {
    const doc = { format: 'nflow-3', blocks: [{ id: 'g', type: 'Gain' }] };
    const copy = JSON.parse(JSON.stringify(doc));
    migrateDiagram(doc);
    expect(doc).toEqual(copy);
  });

  test('serializeDiagram writes nflow-3 with the start time and keeps unmanaged keys', () => {
    const saved = {
      startTime: state.startTime,
      extraRootFields: state.extraRootFields,
      extraMetadata: state.extraMetadata,
    };
    try {
      state.startTime = 2.5;
      state.extraRootFields = { enumTypes: [{ name: 'Mode', literals: ['a', 'b'] }], format: 'x' };
      state.extraMetadata = { ssp: { source: 'model.ssp' }, author: 'ignored' };
      const out = serializeDiagram(state) as any;
      expect(out.format).toBe('nflow-3');
      expect(out.startTime).toBe(2.5);
      expect(out.enumTypes).toEqual([{ name: 'Mode', literals: ['a', 'b'] }]);
      expect(out.metadata.ssp).toEqual({ source: 'model.ssp' });
      expect(out.metadata.author).not.toBe('ignored');
    } finally {
      state.startTime = saved.startTime;
      state.extraRootFields = saved.extraRootFields;
      state.extraMetadata = saved.extraMetadata;
    }
  });

  test('serializeNBlock produces expected fields', () => {
    const base = { version: '1.0.0', format: 'nflow-1', blocks: [], connections: [] } as any;
    const out = serializeNBlock(base, [{ name: 'u1' }], [{ name: 'y' }], {
      parameters: [],
    }) as any;
    expect(out.format).toBe('nblock-2');
    expect(out.inputs).toEqual([{ name: 'u1' }]);
    expect(out.outputs).toEqual([{ name: 'y' }]);
    expect(out.mask).toEqual({ parameters: [] });
  });

  test('serializeNBlock includes description and metadata author when extra provided', () => {
    const base = { version: '1.0.0', format: 'nflow-1', blocks: [], connections: [] } as any;
    const out = serializeNBlock(base, [{ name: 'u1' }], [{ name: 'y' }], false, {
      description: 'MyDesc',
      author: 'Alice',
    }) as any;
    expect(out.format).toBe('nblock-2');
    expect(out.description).toBe('MyDesc');
    expect(out.metadata).toBeDefined();
    expect((out.metadata as any).author).toBe('Alice');
  });

  test('serializeNBlock falls back to diagramData description/metadata when extra not provided', () => {
    const base = {
      version: '1.0.0',
      format: 'nflow-1',
      description: 'DiagDesc',
      metadata: { author: 'Bob', created: '2020-01-01' },
      blocks: [],
      connections: [],
    } as any;
    const out = serializeNBlock(base, [], [], false) as any;
    expect(out.format).toBe('nblock-2');
    expect(out.description).toBe('DiagDesc');
    expect((out.metadata as any).author).toBe('Bob');
  });

  test('serializeNBlock includes variables when non-empty and omits when empty', () => {
    const withVars = {
      version: '1.0.0',
      format: 'nflow-1',
      blocks: [],
      connections: [],
      variables: 'a=1',
    } as any;
    const outWithVars = serializeNBlock(withVars, [], [], false) as any;
    expect(outWithVars).toHaveProperty('variables', 'a=1');

    const emptyVars = {
      version: '1.0.0',
      format: 'nflow-1',
      blocks: [],
      connections: [],
      variables: '',
    } as any;
    const outEmptyVars = serializeNBlock(emptyVars, [], [], false) as any;
    expect(outEmptyVars).not.toHaveProperty('variables');
  });

  test('serializeNBlock writes the block mask at the root so a reusable block round-trips it', () => {
    const base = { version: '1.0.0', format: 'nflow-1', blocks: [], connections: [] } as any;
    const mask = {
      description: 'PI',
      parameters: [
        { name: 'K', prompt: 'K', type: 'edit', evaluate: true, tunable: true, value: 5 },
      ],
    };
    const withMask = serializeNBlock(base, [], [], mask, {}) as any;
    expect(withMask.mask).toEqual(mask);
    expect(withMask.mask).not.toBe(mask);

    const noMask = serializeNBlock(base, [], [], null, {}) as any;
    expect(noMask).not.toHaveProperty('mask');

    // Without a mask argument, the diagram's own root mask is kept.
    const fromRoot = serializeNBlock({ ...base, mask }, [], []) as any;
    expect(fromRoot.mask).toEqual(mask);

    // The written block file reads back with the same mask.
    const back = parseDiagram(JSON.stringify(withMask)) as any;
    expect(back.mask).toEqual(mask);
  });

  test('serializeNBlock includes sampleTime when defined (including 0) and omits when undefined', () => {
    const withSample = {
      version: '1.0.0',
      format: 'nflow-1',
      blocks: [],
      connections: [],
      sampleTime: 0,
    } as any;
    const outWithSample = serializeNBlock(withSample, [], [], false) as any;
    expect(outWithSample.sampleTime).toBe(0);

    const noSample = { version: '1.0.0', format: 'nflow-1', blocks: [], connections: [] } as any;
    const outNoSample = serializeNBlock(noSample, [], [], false) as any;
    expect(outNoSample).not.toHaveProperty('sampleTime');
  });

  test('serializeNBlock trims and includes canvasBackground when non-empty', () => {
    const withCanvas = {
      version: '1.0.0',
      format: 'nflow-1',
      blocks: [],
      connections: [],
      canvasBackground: '  #abc ',
    } as any;
    const out = serializeNBlock(withCanvas, [], [], false) as any;
    expect(out.canvasBackground).toBe('#abc');

    const blankCanvas = {
      version: '1.0.0',
      format: 'nflow-1',
      blocks: [],
      connections: [],
      canvasBackground: '   ',
    } as any;
    const outBlank = serializeNBlock(blankCanvas, [], [], false) as any;
    expect(outBlank).not.toHaveProperty('canvasBackground');
  });

  test('serializeNBlock uses exposedParams when provided and otherwise uses diagram params (without sanitization)', () => {
    const base = {
      version: '1.0.0',
      format: 'nflow-1',
      blocks: [],
      connections: [],
      params: { foo: 'bar', _visible: { a: true } },
    } as any;
    const outBase = serializeNBlock(base, [], [], false) as any;
    expect(outBase.params).toHaveProperty('foo', 'bar');
    // Note: serializeNBlock does not run sanitizeParamsForSave, so `_visible` stays
    expect(outBase.params).toHaveProperty('_visible');

    const extra = {
      version: '1.0.0',
      format: 'nflow-1',
      blocks: [],
      connections: [],
      params: { foo: 'bar' },
    } as any;
    const outExtra = serializeNBlock(extra, [], [], false, {
      exposedParams: { exposed: true },
    }) as any;
    expect(outExtra.params).toEqual({ exposed: true });
  });

  test('serializeDiagram includes locked field', () => {
    state.blocks = new Map();
    state.connections = [];
    state.diagramName = 't';
    state.locked = true;
    const out = serializeDiagram(state as any);
    expect(out.locked).toBe(true);
  });

  test('serializeDiagram writes runtime and sampleTime as numbers', () => {
    state.blocks = new Map();
    state.connections = [];
    state.diagramName = 't';
    (state as any).sampleTime = '0.5';
    const input = document.createElement('input');
    input.id = 'runtimeInput';
    input.value = 'abc';
    document.body.appendChild(input);
    try {
      const out = serializeDiagram(state as any) as any;
      expect(out.runtime).toBe(10);
      expect(out.sampleTime).toBe(0.5);
    } finally {
      input.remove();
      (state as any).sampleTime = undefined;
    }
  });

  test('serializeDiagram reads runtime from the live input even when not wired', () => {
    state.blocks = new Map();
    state.connections = [];
    state.diagramName = 't';
    const input = document.createElement('input');
    input.id = 'runtimeInput';
    input.value = '240';
    document.body.appendChild(input);
    try {
      const out = serializeDiagram(state as any) as any;
      expect(out.runtime).toBe(240);
    } finally {
      input.remove();
    }
  });

  test('serializeDiagram preserves creation and saved metadata without mutating state', () => {
    state.blocks = new Map();
    state.connections = [];
    state.modelVersion = '1.2.0';
    state.author = 'Alice';
    state.createdBy = 'Carol';
    state.created = '2024-01-02T03:04:05.000Z';
    state.lastSavedBy = 'Bob';
    state.lastSavedAt = '2025-02-03T04:05:06.000Z';

    const out = serializeDiagram(state as any) as any;

    expect(out.version).toBe('1.2.0');
    expect(out.metadata).toMatchObject({
      author: 'Alice',
      createdBy: 'Carol',
      created: '2024-01-02T03:04:05.000Z',
      lastSavedBy: 'Bob',
      lastSavedAt: '2025-02-03T04:05:06.000Z',
    });
    expect(state.created).toBe('2024-01-02T03:04:05.000Z');
  });

  test('save serialization stamps the current author and commits only on request', () => {
    state.blocks = new Map();
    state.connections = [];
    state.modelVersion = '1.0.0';
    state.currentUser = 'Carol';
    state.author = 'Alice';
    state.created = '2024-01-02T03:04:05.000Z';
    state.lastSavedBy = '';
    state.lastSavedAt = '';

    const out = serializeDiagramForSave(state as any, '2026-08-08T18:35:29.000Z') as any;

    expect(out.metadata.lastSavedBy).toBe('Carol');
    expect(out.metadata.lastSavedAt).toBe('2026-08-08T18:35:29.000Z');
    expect(state.lastSavedAt).toBe('');

    commitSerializedSaveMetadata(state as any, out);
    expect(state.lastSavedBy).toBe('Carol');
    expect(state.lastSavedAt).toBe('2026-08-08T18:35:29.000Z');
  });

  test('serializeDiagram preserves signed block coordinates', () => {
    state.blocks = new Map([
      [
        'src',
        {
          id: 'src',
          type: 'Sin',
          x: -40,
          y: -20,
          rotation: 0,
          params: {},
        },
      ],
    ] as any);
    state.connections = [];
    state.diagramName = 'signed';
    const out = serializeDiagram(state as any) as any;
    expect(out.blocks[0].x).toBe(-40);
    expect(out.blocks[0].y).toBe(-20);
  });

  test('serializeBlock ignores circular renderer state', () => {
    const block: Record<string, any> = {
      id: 'gain',
      type: 'Gain',
      x: 21,
      y: 39,
      params: { Gain: 2 },
    };
    block.renderSegments = [{ owner: block }];

    expect(serializeBlock(block)).toEqual({
      id: 'gain',
      type: 'Gain',
      x: 21,
      y: 39,
      rotation: 0,
      params: { Gain: 2 },
    });
  });

  test('serializeConnection ignores circular renderer state', () => {
    const connection: Record<string, any> = {
      from: 'source',
      to: 'sink',
      fromIndex: 0,
      toIndex: 1,
      points: [
        { x: 1, y: 2 },
        { x: 3, y: 4, pin: true },
      ],
    };
    connection.renderSegments = [{ owner: connection }];

    expect(serializeConnection(connection)).toEqual({
      from: 'source',
      to: 'sink',
      fromIndex: 0,
      toIndex: 1,
      points: [
        [1, 2],
        [3, 4, 1],
      ],
    });
  });

  test('serializeDiagram preserves explicit realTime mode only when set', () => {
    state.blocks = new Map();
    state.connections = [];
    state.diagramName = 't';
    state.realTime = false;
    let out = serializeDiagram(state as any);
    expect(out.realTime).toBe(false);

    state.realTime = undefined;
    out = serializeDiagram(state as any);
    expect(out).not.toHaveProperty('realTime');
  });
});
//=============================================================================
export {};
//=============================================================================
