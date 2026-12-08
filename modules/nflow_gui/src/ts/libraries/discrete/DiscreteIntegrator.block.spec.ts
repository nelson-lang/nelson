//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// DiscreteIntegrator and Delay: the palette entries, the code generation
// support shown by the editor, the inspector fields built from the parameter
// specs and the ports that follow the parameters.
//=============================================================================
/* eslint-disable @typescript-eslint/no-explicit-any */
import { describe, test, expect } from 'vitest';
import manifest from '../../../../../nflow_blocks/libraries/discrete/library.json';
import { getBlockCapabilities } from '../../blocks/block-capabilities.js';
import { fieldsFromParamSpecs } from '../../blocks/param-spec-fields.js';
import { blockDefinitions, delayResizer, discreteIntegratorResizer } from './blocks.js';
//=============================================================================
const entryOf = (type: string) => (manifest as any).blocks.find((b: any) => b.type === type);
//=============================================================================
describe('DiscreteIntegrator', () => {
  test('is in the discrete library with the de facto standard parameters', () => {
    const entry = entryOf('DiscreteIntegrator');
    expect(entry).toBeDefined();
    expect(entry.defaultParams.IntegratorMethod).toBe('Integration: Forward Euler');
    expect(entry.defaultParams.SampleTime).toBe(1);
    expect(entry.paramSpecs.IntegratorMethod.values).toEqual([
      'Integration: Forward Euler',
      'Integration: Backward Euler',
      'Integration: Trapezoidal',
      'Accumulation: Forward Euler',
      'Accumulation: Backward Euler',
      'Accumulation: Trapezoidal',
    ]);
    expect(entry.paramSpecs.ExternalReset.values).toEqual([
      'none',
      'rising',
      'falling',
      'either',
      'level',
      'sampled level',
    ]);
    const caps = getBlockCapabilities({ type: 'DiscreteIntegrator' });
    expect(caps.c).toBe('supported');
    expect(caps.rust).toBe('supported');
  });
  test('the inspector lists the methods and the checkboxes', () => {
    const entry = entryOf('DiscreteIntegrator');
    const fields = fieldsFromParamSpecs(entry.paramSpecs, entry.defaultParams);
    const method = fields.find((f) => f.key === 'IntegratorMethod');
    expect(method?.inputType).toBe('select');
    expect(fields.find((f) => f.key === 'ShowStatePort')?.inputType).toBe('checkbox');
  });
  test('the ports follow the parameters: u, reset, x0 in; y, sat, state out', () => {
    const block: any = { params: { ExternalReset: 'rising', InitialConditionSource: 'external' } };
    discreteIntegratorResizer(block);
    expect(block.dynamicInputs).toHaveLength(3);
    expect(block.dynamicOutputs).toHaveLength(1);
    const outputs: any = { params: { ShowSaturationPort: true, ShowStatePort: true } };
    discreteIntegratorResizer(outputs);
    expect(outputs.dynamicInputs).toHaveLength(1);
    expect(outputs.dynamicOutputs).toHaveLength(3);
    expect(blockDefinitions.DiscreteIntegrator.resize).toBe(discreteIntegratorResizer);
  });
});
//=============================================================================
describe('Delay', () => {
  test('keeps its defaults and declares the new parameters', () => {
    const entry = entryOf('Delay');
    expect(entry.defaultParams.DelayLength).toBe(1);
    expect(entry.defaultParams.SampleTime).toBe(0.1);
    expect(entry.defaultParams.InitialCondition).toBe(0);
    expect(entry.defaultParams.ExternalReset).toBe('None');
    expect(entry.paramSpecs.ExternalReset.values).toEqual([
      'None',
      'Rising',
      'Falling',
      'Either',
      'Level',
      'Level hold',
    ]);
  });
  test('the ports follow the parameters: u, d, enable, reset, x0', () => {
    const plain: any = { params: { DelayLength: 3 } };
    delayResizer(plain);
    expect(plain.dynamicInputs).toHaveLength(1);
    const all: any = {
      params: {
        DelayLengthSource: 'Input port',
        ShowEnablePort: true,
        ExternalReset: 'Level hold',
        InitialConditionSource: 'Input port',
      },
    };
    delayResizer(all);
    expect(all.dynamicInputs).toHaveLength(5);
    expect(all.dynamicOutputs).toHaveLength(1);
    expect(all.height).toBeGreaterThanOrEqual(120);
  });
});
//=============================================================================
