//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it } from 'vitest';
import type { Block } from '../inspector.js';
import {
  collectDashboardTargets,
  dashboardBindingKinds,
  validateDashboardBinding,
} from './dashboard.js';
//=============================================================================
describe('dashboard inspector binding model', () => {
  it('restricts bindings according to the block family', () => {
    expect(dashboardBindingKinds('Gauge')).toEqual(['signal']);
    expect(dashboardBindingKinds('Slider')).toEqual(['parameter', 'variable']);
    expect(dashboardBindingKinds('CallbackButton')).toEqual([]);
  });

  it('builds stable nested paths and excludes dashboard targets', () => {
    const blocks = [
      {
        id: 'sub',
        type: 'SubSystem',
        params: {
          name: 'Plant',
          subsystem: {
            blocks: [
              { id: 'gain', type: 'Gain', params: { name: 'Gain', Gain: 2 } },
              { id: 'ui', type: 'DashboardDisplay', params: {} },
            ],
          },
        },
      },
    ] as unknown as Block[];
    const targets = collectDashboardTargets(blocks);
    expect(targets.map((target) => target.path)).toEqual([['sub'], ['sub', 'gain']]);
    expect(targets[1].label).toContain('Plant / Gain');
  });

  it('validates parameters, variables, elements and signal ports', () => {
    const target = {
      id: 'gain',
      type: 'Gain',
      outputs: 1,
      params: { Gain: 2, Vector: [10, 20], Label: 'x' },
    } as unknown as Block;
    const targets = collectDashboardTargets([target]);
    const variables = {
      scalar: 3,
      vector: [
        [1, 2],
        [3, 4],
      ],
    };

    expect(
      validateDashboardBinding(
        'Slider',
        { kind: 'parameter', blockPath: ['gain'], paramName: 'Vector', element: '(2)' },
        targets,
        variables
      ).valid
    ).toBe(true);
    expect(
      validateDashboardBinding(
        'Slider',
        { kind: 'variable', varName: 'vector', element: '(2,1)' },
        targets,
        variables
      ).valid
    ).toBe(true);
    expect(
      validateDashboardBinding(
        'Slider',
        { kind: 'parameter', blockPath: ['gain'], paramName: 'Label' },
        targets,
        variables
      ).message
    ).toBe('Target must be numeric and scalar');
    expect(
      validateDashboardBinding(
        'DashboardDisplay',
        { kind: 'signal', blockPath: ['gain'], outputPortIndex: 2 },
        targets,
        variables
      ).message
    ).toBe('Invalid output port');
  });
});
//=============================================================================
