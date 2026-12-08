//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Inspector panels of the blocks made by new_block.m. The tool
// writes one entry per block before the marker line; a block whose panel needs
// more than plain fields moves to its own renderer.
//=============================================================================
import type { Block } from '../inspector.js';
import type { BlockPanelDeps } from '../inspector-block.js';
import {
  renderGenericFieldsPanel,
  renderStaticInspectorPanel,
} from '../components/inspector-fields.js';
import { registerRenderer } from '../inspector-registry.js';
import type { FieldDef } from '../inspector-utils.js';
//=============================================================================
export type GeneratedPanel = { text: string; fields: FieldDef[] };
//=============================================================================
export const GENERATED_PANELS: Record<string, GeneratedPanel> = {
  Memory: {
    text: 'Outputs its input from the previous major step.',
    fields: [
      {
        key: 'InitialCondition',
        label: 'Initial condition',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
      {
        key: 'InheritSampleTime',
        label: 'Inherit sample time',
        inputType: 'checkbox',
        event: 'change',
        callUpdate: true,
      },
    ],
  },
  DiscreteDerivative: {
    text: 'Discrete-time derivative: y(k) = K*u(k)/Ts - K*u(k-1)/Ts.',
    fields: [
      { key: 'gainval', label: 'gainval', inputType: 'text', event: 'change', callUpdate: true },
      {
        key: 'ICPrevScaledInput',
        label: 'ICPrevScaledInput',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
      {
        key: 'SampleTime',
        label: 'SampleTime',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
    ],
  },
  DiscreteFilter: {
    text: 'Discrete filter with numerator and denominator in ascending powers of z^-1.',
    fields: [
      {
        key: 'Numerator',
        label: 'Numerator',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
      {
        key: 'Denominator',
        label: 'Denominator',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
      {
        key: 'InitialStates',
        label: 'InitialStates',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
      {
        key: 'SampleTime',
        label: 'SampleTime',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
    ],
  },
  DiscreteFir: {
    text: 'Finite impulse response filter: y(k) = sum of h(i) u(k-i).',
    fields: [
      {
        key: 'Coefficients',
        label: 'Coefficients',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
      {
        key: 'InitialStates',
        label: 'InitialStates',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
      {
        key: 'SampleTime',
        label: 'SampleTime',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
    ],
  },
  DiscreteZeroPole: {
    text: 'Discrete transfer function given by its zeros, poles and gain: K (z-z1)...(z-zm) / ((z-p1)...(z-pn)).',
    fields: [
      { key: 'Zeros', label: 'Zeros', inputType: 'text', event: 'change', callUpdate: true },
      { key: 'Poles', label: 'Poles', inputType: 'text', event: 'change', callUpdate: true },
      { key: 'Gain', label: 'Gain', inputType: 'text', event: 'change', callUpdate: true },
      {
        key: 'SampleTime',
        label: 'SampleTime',
        inputType: 'text',
        event: 'change',
        callUpdate: true,
      },
    ],
  },
  ZeroPole: {
    text: 'Continuous transfer function given by its zeros, poles and gain: K (s-z1)...(s-zm) / ((s-p1)...(s-pn)).',
    fields: [
      { key: 'Zeros', label: 'Zeros', inputType: 'text', event: 'change', callUpdate: true },
      { key: 'Poles', label: 'Poles', inputType: 'text', event: 'change', callUpdate: true },
      { key: 'Gain', label: 'Gain', inputType: 'text', event: 'change', callUpdate: true },
    ],
  },
  SaturationDynamic: {
    text: 'Bounds the input u to the limits given by the signals up and lo: y = up when u > up, y = lo when u < lo, y = u otherwise.',
    fields: [],
  },
  DeadZoneDynamic: {
    text: 'Zero output inside the zone [lo, up] given by the signals up and lo: y = u - up when u > up, y = u - lo when u < lo, y = 0 otherwise.',
    fields: [],
  },
  RateLimiterDynamic: {
    text: 'Limits the rate of change of u to the slopes given by the signals up (rising) and lo (falling): y(k) = min(max(u(k), y(k-1) + lo*dt), y(k-1) + up*dt), with y(0) = u(0).',
    fields: [],
  },
  Polar2Cart: {
    text: 'Converts polar coordinates (r, theta in radians) to Cartesian coordinates: x = r cos(theta), y = r sin(theta), element by element.',
    fields: [],
  },
  Cart2Polar: {
    text: 'Converts Cartesian coordinates (x, y) to polar coordinates: r = sqrt(x^2 + y^2), theta = atan2(y, x) in radians, element by element.',
    fields: [],
  },
  // new_block: panels (the generator inserts the entries above this line)
};
//=============================================================================
export function renderGenerated(block: Block, deps: BlockPanelDeps): boolean {
  const panel = GENERATED_PANELS[String(block.type)];
  if (!panel) return false;
  if (panel.fields.length === 0) {
    renderStaticInspectorPanel(deps.inspectorBody, panel.text);
  } else {
    renderGenericFieldsPanel(deps.inspectorBody, block, deps, panel.fields);
  }
  return true;
}
//=============================================================================
try {
  registerRenderer(renderGenerated);
} catch (_e) {}
//=============================================================================
