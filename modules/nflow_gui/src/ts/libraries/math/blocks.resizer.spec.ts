//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { trigFunctionResizer, mathFunctionResizer, sumResizer, blockDefinitions } from './blocks';
//=============================================================================
describe('trigFunctionResizer', () => {
  test('unary function: 1 input, 1 output', () => {
    const probe: any = { params: { Function: 'sin' } };
    trigFunctionResizer(probe);
    expect(probe.dynamicInputs).toHaveLength(1);
    expect(probe.dynamicOutputs).toHaveLength(1);
  });

  test('atan2: 2 inputs, 1 output', () => {
    const probe: any = { params: { Function: 'atan2' } };
    trigFunctionResizer(probe);
    expect(probe.dynamicInputs).toHaveLength(2);
    expect(probe.dynamicOutputs).toHaveLength(1);
    probe.dynamicInputs.forEach((p: any) => expect(p.side).toBe('left'));
  });

  test('sincos: 1 input, 2 outputs', () => {
    const probe: any = { params: { Function: 'sincos' } };
    trigFunctionResizer(probe);
    expect(probe.dynamicInputs).toHaveLength(1);
    expect(probe.dynamicOutputs).toHaveLength(2);
    probe.dynamicOutputs.forEach((p: any) => expect(p.side).toBe('right'));
  });

  test('falls back to unary when params absent', () => {
    const probe: any = {};
    trigFunctionResizer(probe);
    expect(probe.dynamicInputs).toHaveLength(1);
    expect(probe.dynamicOutputs).toHaveLength(1);
  });
});
//=============================================================================
describe('mathFunctionResizer', () => {
  test.each(['exp', 'log', '10^u', 'log10', 'magnitude^2', 'square', 'conj', 'reciprocal'])(
    'unary function %s: 1 input',
    (fn) => {
      const probe: any = { params: { Function: fn } };
      mathFunctionResizer(probe);
      expect(probe.dynamicInputs).toHaveLength(1);
      expect(probe.dynamicOutputs).toHaveLength(1);
    }
  );

  test.each(['pow', 'hypot', 'rem', 'mod'])('binary function %s: 2 inputs', (fn) => {
    const probe: any = { params: { Function: fn } };
    mathFunctionResizer(probe);
    expect(probe.dynamicInputs).toHaveLength(2);
    expect(probe.dynamicOutputs).toHaveLength(1);
  });

  test('falls back to unary when params absent', () => {
    const probe: any = {};
    mathFunctionResizer(probe);
    expect(probe.dynamicInputs).toHaveLength(1);
  });
});
//=============================================================================
describe('math blockDefinitions', () => {
  test('exports resizers and preserves manifest renderers', () => {
    expect(typeof blockDefinitions.Trigonometry.resize).toBe('function');
    expect(typeof blockDefinitions.Math.resize).toBe('function');
    expect(typeof blockDefinitions.Trigonometry.render).toBe('function');
    expect(typeof blockDefinitions.Math.render).toBe('function');
  });
});
//=============================================================================

describe('sumResizer', () => {
  test('positions each signed input on a vertical block', () => {
    const block: any = { params: { Inputs: '+-++-' } };
    sumResizer(block);
    expect(block.dynamicInputs).toHaveLength(5);
    expect(block.dynamicInputs.map((port: any) => port.y)).toEqual([10, 30, 50, 70, 90]);
    expect(block.dynamicOutputs[0].y).toBe(50);
  });
});

test('sum accepts a numeric input count', () => {
  const block: any = { params: { Inputs: '4' } };
  sumResizer(block);
  expect(block.dynamicInputs).toHaveLength(4);
});

test('sum restores user-selected dimensions while keeping port spacing', () => {
  const block: any = { params: { Inputs: '+++', width: 80, height: 120 } };
  sumResizer(block);
  expect([block.width, block.height]).toEqual([80, 120]);
  expect(block.dynamicInputs.map((p: any) => p.y)).toEqual([20, 60, 100]);
  expect(block.dynamicOutputs[0].x).toBe(80);
});

test('function resizer restores width and height', () => {
  const block: any = { params: { Function: 'sincos', width: 120, height: 100 } };
  trigFunctionResizer(block);
  expect([block.width, block.height]).toEqual([120, 100]);
  expect(block.dynamicOutputs.map((p: any) => [p.x, p.y])).toEqual([
    [120, 40],
    [120, 60],
  ]);
});
