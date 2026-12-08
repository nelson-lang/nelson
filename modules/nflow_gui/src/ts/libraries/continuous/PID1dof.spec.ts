//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { vi } from 'vitest';
import fs from 'fs';
import path from 'path';
import manifest from '../../../../../nflow_blocks/libraries/continuous/library.json';
import { fieldsFromParamSpecs } from '../../blocks/param-spec-fields.js';
import { getBlockCapabilities } from '../../blocks/block-capabilities.js';
//=============================================================================
let pid: any;
beforeAll(async () => {
  const br = (await import('../../app/blocks-registry.js')).default;
  pid = br.getDefinitions()['PID1dof']?.render as any;
});
//=============================================================================
function makeHelpers() {
  const svgRect = vi.fn(() => document.createElement('div'));
  const createSvgElement = vi.fn(() => document.createElement('div'));
  const renderTeXMath = vi.fn();
  return { svgRect, createSvgElement, renderTeXMath } as any;
}
//=============================================================================
test('pid renderer calls helpers', () => {
  const h = makeHelpers();
  const g = document.createElement('div');
  const b: any = { group: g, width: 26, height: 14 };
  pid(b, h);
  expect(h.svgRect).toHaveBeenCalled();
  expect(h.createSvgElement).toHaveBeenCalled();
  expect(h.renderTeXMath).toHaveBeenCalled();
});
//=============================================================================
//=============================================================================
// The full PID of the de facto standard (I6.4): the inspector is built from the
// parameter specs of the manifest.
//=============================================================================
const entry = (manifest as any).blocks.find((b: any) => b.type === 'PID1dof');
//=============================================================================
test('PID1dof declares the parameters of the de facto standard with its defaults', () => {
  expect(entry.defaultParams).toEqual({
    Controller: 'PID',
    Form: 'Parallel',
    TimeDomain: 'Continuous-time',
    SampleTime: -1,
    IntegratorMethod: 'Forward Euler',
    FilterMethod: 'Forward Euler',
    P: 1,
    I: 1,
    D: 0,
    N: 100,
    InitialConditionForIntegrator: 0,
    InitialConditionForFilter: 0,
    LimitOutput: false,
    UpperSaturationLimit: 'inf',
    LowerSaturationLimit: '-inf',
    AntiWindupMode: 'none',
    Kb: 1,
  });
  expect(entry.paramSpecs.Controller.values).toEqual(['PID', 'PI', 'PD', 'P', 'I']);
  expect(entry.paramSpecs.TimeDomain.values).toEqual(['Continuous-time', 'Discrete-time']);
  expect(entry.paramSpecs.AntiWindupMode.values).toEqual(['none', 'back-calculation', 'clamping']);
  const caps = getBlockCapabilities({ type: 'PID1dof' });
  expect(caps.c).toBe('supported');
  expect(caps.rust).toBe('supported');
});
//=============================================================================
test('PID1dof inspector: lists for the choices, a checkbox for LimitOutput, text for the gains', () => {
  const fields = fieldsFromParamSpecs(entry.paramSpecs, entry.defaultParams);
  const kind = (key: string) => fields.find((f) => f.key === key)?.inputType;
  for (const key of [
    'Controller',
    'Form',
    'TimeDomain',
    'IntegratorMethod',
    'FilterMethod',
    'AntiWindupMode',
  ]) {
    expect(kind(key)).toBe('select');
  }
  expect(kind('LimitOutput')).toBe('checkbox');
  for (const key of ['P', 'I', 'D', 'N', 'SampleTime', 'Kb', 'UpperSaturationLimit']) {
    expect(kind(key)).toBe('text');
  }
});
//=============================================================================
