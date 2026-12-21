//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { isDashboardType } from './dashboard-types.js';
export type CodegenCapability =
  | 'supported'
  | 'model-dependent'
  | 'tunable'
  | 'instrumentation'
  | 'unsupported';
export type BlockCapabilities = {
  c: CodegenCapability;
  rust: CodegenCapability;
  modelicaRequired: boolean;
};
//=============================================================================
type CapabilityBlock = {
  type?: unknown;
  acausal?: unknown;
  physicalPins?: unknown;
};
//=============================================================================
// Mirrors the direct C/Rust support stamped into the block help from the
// authoritative native code-generation registry. Blocks lowered as part of a
// complete diagram are reported separately as model-dependent.
const DIRECT_CODEGEN_TYPES = new Set([
  'Abs',
  'Backlash',
  'Bias',
  'chirp',
  'Clock',
  'CompareToConstant',
  'CompareToZero',
  'Constant',
  'crossProduct',
  'DeadZoneDynamic',
  'Delay',
  'DeadZone',
  'DiscreteDerivative',
  'DiscreteFilter',
  'DiscreteFir',
  'DiscreteZeroPole',
  'Memory',
  'DiscreteIntegrator',
  'SaturationDynamic',
  'TransportDelay',
  'Derivative',
  'Difference',
  'LookupNDDirect',
  'Display',
  'DotProduct',
  'DiscreteStateSpace',
  'DiscreteTransferFcn',
  'ToFile',
  'FromFile',
  'foh',
  'FromWorkspace',
  'Gain',
  'hpf',
  'impulse',
  'Integrator',
  'Lookup_n-D',
  'lpf',
  'Math',
  'MinMax',
  'Product',
  'MultiPortSwitch',
  'UnaryMinus',
  'UniformRandomNumber',
  'PID1dof',
  'Quantizer',
  'Ramp',
  'RateLimiter',
  'RelationalOperator',
  'Rounding',
  'Saturate',
  'Scope',
  'Signum',
  'Sin',
  'Sqrt',
  'StateSpace',
  'Step',
  'Sum',
  'Switch',
  'TransferFcn',
  'ManualSwitch',
  'ToWorkspace',
  'Trigonometry',
  'UnitDelay',
  'xyScope',
  'xyzScope',
  'ZeroOrderHold',
  'ZeroPole',
  'Assertion',
  'Cart2Polar',
  'Polar2Cart',
  'RateLimiterDynamic',
  'TappedDelayLine',
]);
//=============================================================================
const NON_GENERATABLE_TYPES = new Set([
  'constraint',
  'fmu',
  'fmuMe',
  'If',
  'Merge',
  'modelica',
  'nelsonFunction',
  'SwitchCase',
]);
//=============================================================================
function normalizeType(value: unknown): string {
  const type = String(value ?? '');
  const parts = type.split('.');
  return parts[parts.length - 1] || type;
}
//=============================================================================
export function getBlockCapabilities(block: CapabilityBlock): BlockCapabilities {
  const type = normalizeType(block.type);
  const isAcausal = block.acausal === true || Array.isArray(block.physicalPins);
  let codegen: CodegenCapability = 'model-dependent';

  const dashboardObserver = new Set([
    'DashboardScope',
    'DashboardDisplay',
    'Gauge',
    'HalfGauge',
    'QuarterGauge',
    'LinearGauge',
    'Lamp',
    'MultiStateImage',
  ]);

  if (dashboardObserver.has(type)) {
    codegen = 'instrumentation';
  } else if (type === 'CallbackButton') {
    codegen = 'unsupported';
  } else if (isDashboardType(type)) {
    codegen = 'tunable';
  } else if (DIRECT_CODEGEN_TYPES.has(type)) {
    codegen = 'supported';
  } else if (NON_GENERATABLE_TYPES.has(type)) {
    codegen = 'unsupported';
  } else if (isAcausal || type === 'SubSystem') {
    codegen = 'model-dependent';
  }

  return {
    c: codegen,
    rust: codegen,
    modelicaRequired: type === 'modelica',
  };
}
//=============================================================================
