//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
/* eslint-disable @typescript-eslint/no-explicit-any */
import { describe, test, expect } from 'vitest';
import {
  instancePortCount,
  actualPortCounts,
  portCountsChanged,
  survivingConnections,
  remapSelectorConnections,
} from './port-rebuild';
//=============================================================================
const ports = (inputs: number, outputs: number) => [
  ...Array.from({ length: inputs }, (_, index) => ({ type: 'in', index })),
  ...Array.from({ length: outputs }, (_, index) => ({ type: 'out', index })),
];
//=============================================================================
describe('instancePortCount', () => {
  test('mux: inputs follow the Inputs param, one output', () => {
    expect(instancePortCount({ type: 'Mux', params: { Inputs: 4 } })).toEqual({
      inputs: 4,
      outputs: 1,
    });
  });
  test('stringConcatenate: inputs follow the Inputs param (default 2)', () => {
    expect(instancePortCount({ type: 'stringConcatenate', params: { Inputs: 3 } })).toEqual({
      inputs: 3,
      outputs: 1,
    });
    expect(instancePortCount({ type: 'stringConcatenate', params: {} })).toEqual({
      inputs: 2,
      outputs: 1,
    });
  });
  test('demux: outputs follow the Outputs param, one input', () => {
    expect(instancePortCount({ type: 'Demux', params: { Outputs: 3 } })).toEqual({
      inputs: 1,
      outputs: 3,
    });
  });
  test('sum: inputs are the sign count', () => {
    expect(instancePortCount({ type: 'Sum', params: { Inputs: '+-+' } })).toEqual({
      inputs: 3,
      outputs: 1,
    });
    expect(instancePortCount({ type: 'Sum', params: { Inputs: '++' } })?.inputs).toBe(2);
  });
  test('Logic: NOT has one input, the other operators follow Inputs', () => {
    expect(instancePortCount({ type: 'Logic', params: { Operator: 'NOT' } })).toEqual({
      inputs: 1,
      outputs: 1,
    });
    expect(instancePortCount({ type: 'Logic', params: { Operator: 'AND' } })?.inputs).toBe(2);
    expect(
      instancePortCount({ type: 'Logic', params: { Operator: 'XOR', Inputs: '3' } })?.inputs
    ).toBe(3);
  });
  test('MinMax follows Inputs (one input by default)', () => {
    expect(instancePortCount({ type: 'MinMax', params: {} })).toEqual({ inputs: 1, outputs: 1 });
    expect(instancePortCount({ type: 'MinMax', params: { Inputs: '3' } })?.inputs).toBe(3);
  });
  test('Lookup_n-D takes one input per table dimension', () => {
    expect(instancePortCount({ type: 'Lookup_n-D', params: {} })?.inputs).toBe(2);
    expect(
      instancePortCount({ type: 'Lookup_n-D', params: { NumberOfTableDimensions: 1 } })?.inputs
    ).toBe(1);
  });
  test('multiportSwitch: one control input plus the data inputs', () => {
    expect(instancePortCount({ type: 'MultiPortSwitch', params: { DataPortCount: 3 } })).toEqual({
      inputs: 4,
      outputs: 1,
    });
  });
  test('non-structural blocks return null', () => {
    expect(instancePortCount({ type: 'Gain', params: { Gain: 2 } })).toBeNull();
    expect(instancePortCount({ type: 'Scope', params: {} })).toBeNull();
  });
  test('clamps to sane minimums', () => {
    expect(instancePortCount({ type: 'Mux', params: { Inputs: 0 } })?.inputs).toBe(1);
    expect(instancePortCount({ type: 'Sum', params: { Inputs: '' } })?.inputs).toBe(1);
  });
  test('discreteIntegrator: reset and x0 inputs, saturation and state outputs', () => {
    expect(instancePortCount({ type: 'DiscreteIntegrator', params: {} })).toEqual({
      inputs: 1,
      outputs: 1,
    });
    expect(
      instancePortCount({
        type: 'DiscreteIntegrator',
        params: {
          ExternalReset: 'sampled level',
          InitialConditionSource: 'external',
          ShowSaturationPort: true,
          ShowStatePort: 'on',
        },
      })
    ).toEqual({ inputs: 3, outputs: 3 });
  });
  test('delay: d, enable, reset and x0 inputs follow the parameters', () => {
    expect(instancePortCount({ type: 'Delay', params: { DelayLength: 4 } })).toEqual({
      inputs: 1,
      outputs: 1,
    });
    expect(
      instancePortCount({
        type: 'Delay',
        params: { DelayLengthSource: 'Input port', ExternalReset: 'Rising', ShowEnablePort: true },
      })
    ).toEqual({ inputs: 4, outputs: 1 });
    expect(portCountsChanged({ type: 'Delay', params: {}, ports: ports(1, 1) })).toBe(false);
  });
});
//=============================================================================
describe('actualPortCounts', () => {
  test('counts rendered in/out ports', () => {
    expect(actualPortCounts({ ports: ports(3, 1) })).toEqual({ inputs: 3, outputs: 1 });
  });
  test('tolerates a missing ports array', () => {
    expect(actualPortCounts({})).toEqual({ inputs: 0, outputs: 0 });
  });
});
//=============================================================================
describe('portCountsChanged', () => {
  test('true when the param count differs from the rendered ports', () => {
    expect(portCountsChanged({ type: 'Mux', params: { Inputs: 4 }, ports: ports(2, 1) })).toBe(
      true
    );
  });
  test('false when they already match', () => {
    expect(portCountsChanged({ type: 'Mux', params: { Inputs: 2 }, ports: ports(2, 1) })).toBe(
      false
    );
  });
  test('false for non-structural blocks', () => {
    expect(portCountsChanged({ type: 'Gain', params: { Gain: 9 }, ports: ports(1, 1) })).toBe(
      false
    );
  });
});
//=============================================================================
describe('survivingConnections', () => {
  const conns = [
    { from: 'src', to: 'mux', fromIndex: 0, toIndex: 0 },
    { from: 'src2', to: 'mux', fromIndex: 0, toIndex: 2 }, // lost when mux shrinks to 2 inputs
    { from: 'mux', to: 'sink', fromIndex: 0, toIndex: 0 },
  ];
  test('drops wires addressing a removed input port', () => {
    const kept = survivingConnections(conns, 'mux', { inputs: 2, outputs: 1 });
    expect(kept).toHaveLength(2);
    expect(kept.find((c) => c.toIndex === 2)).toBeUndefined();
  });
  test('keeps every wire when the ports still cover them', () => {
    const kept = survivingConnections(conns, 'mux', { inputs: 3, outputs: 1 });
    expect(kept).toHaveLength(3);
  });
  test('validates the output side too', () => {
    const out = [{ from: 'demux', to: 'sink', fromIndex: 2, toIndex: 0 }];
    expect(survivingConnections(out, 'demux', { inputs: 1, outputs: 2 })).toHaveLength(0);
    expect(survivingConnections(out, 'demux', { inputs: 1, outputs: 3 })).toHaveLength(1);
  });
});
//=============================================================================

test('selector outputs retain their selected member after reorder', () => {
  const wires = [
    { from: 'sel', to: 'sinkA', fromIndex: 0, toIndex: 0 },
    { from: 'sel', to: 'sinkB', fromIndex: 1, toIndex: 0 },
  ];
  const reordered = remapSelectorConnections(wires, 'sel', ['a', 'b'], ['b', 'a'], false, false);
  expect(reordered.map((wire) => wire.fromIndex)).toEqual([1, 0]);
  const removed = remapSelectorConnections(wires, 'sel', ['a', 'b'], ['b'], false, false);
  expect(survivingConnections(removed, 'sel', { inputs: 1, outputs: 1 })).toEqual([
    { ...wires[1], fromIndex: 0 },
  ]);
  expect(
    survivingConnections(
      remapSelectorConnections(wires, 'sel', ['a', 'b'], ['a', 'b'], false, true),
      'sel',
      { inputs: 1, outputs: 1 }
    )
  ).toEqual([]);
});
