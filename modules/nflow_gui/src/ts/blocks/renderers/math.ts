//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { Block } from '../inspector.js';
import type { BlockPanelDeps } from '../inspector-block.js';
import * as FieldNames from '../../FieldNames.js';
import { parseProductInputs } from '../product-inputs.js';
import type { FieldDef } from '../inspector-utils.js';
import { registerRenderer } from '../inspector-registry.js';
import {
  renderGenericFieldsPanel,
  renderStaticInspectorPanel,
} from '../components/inspector-fields.js';
//=============================================================================
const STATIC_PANELS: Record<string, string> = {
  UnaryMinus: 'Negate input',
};
//=============================================================================
const BIAS_FIELDS: FieldDef[] = [
  {
    key: FieldNames.kBias,
    label: 'Bias',
    inputType: 'text',
    event: 'input',
    attrs: { step: '0.1' },
    callUpdate: true,
  },
];
//=============================================================================
const USER_FUNC_FIELDS: FieldDef[] = [
  {
    key: FieldNames.kExpr,
    label: 'Function',
    inputType: 'text',
    event: 'input',
    callUpdate: true,
  },
];
//=============================================================================
// Math block functions, de facto standard list. The trigonometric functions,
// sqrt and sign are separate blocks (Trigonometry, Sqrt, Signum).
const MATH_FUNCTION_OPTIONS = [
  { value: 'exp', label: 'exp' },
  { value: 'log', label: 'log' },
  { value: '10^u', label: '10^u' },
  { value: 'log10', label: 'log10' },
  { value: 'magnitude^2', label: 'magnitude^2' },
  { value: 'square', label: 'square' },
  { value: 'pow', label: 'pow (2 inputs)' },
  { value: 'conj', label: 'conj' },
  { value: 'reciprocal', label: 'reciprocal' },
  { value: 'hypot', label: 'hypot (2 inputs)' },
  { value: 'rem', label: 'rem (2 inputs)' },
  { value: 'mod', label: 'mod (2 inputs)' },
];
//=============================================================================
const MATH_FUNCTION_FIELDS: FieldDef[] = [
  {
    key: FieldNames.kFunction,
    label: 'Function',
    inputType: 'select',
    event: 'change',
    callUpdate: true,
    options: MATH_FUNCTION_OPTIONS,
  },
];
//=============================================================================
const TRIG_FUNCTION_OPTIONS = [
  { value: 'sin', label: 'sin' },
  { value: 'cos', label: 'cos' },
  { value: 'tan', label: 'tan' },
  { value: 'asin', label: 'asin' },
  { value: 'acos', label: 'acos' },
  { value: 'atan', label: 'atan' },
  { value: 'sinh', label: 'sinh' },
  { value: 'cosh', label: 'cosh' },
  { value: 'tanh', label: 'tanh' },
  { value: 'asinh', label: 'asinh' },
  { value: 'acosh', label: 'acosh' },
  { value: 'atanh', label: 'atanh' },
  { value: 'atan2', label: 'atan2 (2 inputs)' },
  { value: 'sincos', label: 'sincos (2 outputs)' },
];
//=============================================================================
const TRIG_FIELDS: FieldDef[] = [
  {
    key: FieldNames.kFunction,
    label: 'Function',
    inputType: 'select',
    event: 'change',
    callUpdate: true,
    options: TRIG_FUNCTION_OPTIONS,
  },
];
//=============================================================================
const ROUNDING_OPERATOR_OPTIONS = [
  { value: 'floor', label: 'floor' },
  { value: 'ceil', label: 'ceil' },
  { value: 'round', label: 'round' },
  { value: 'fix', label: 'fix' },
];
//=============================================================================
const ROUNDING_FIELDS: FieldDef[] = [
  {
    key: FieldNames.kOperator,
    label: 'Operator',
    inputType: 'select',
    event: 'change',
    callUpdate: true,
    options: ROUNDING_OPERATOR_OPTIONS,
  },
];
//=============================================================================
const SQRT_FUNCTION_OPTIONS = [
  { value: 'sqrt', label: 'sqrt' },
  { value: 'signedSqrt', label: 'signedSqrt' },
  { value: 'rSqrt', label: 'rSqrt' },
];
//=============================================================================
const SQRT_FIELDS: FieldDef[] = [
  {
    key: FieldNames.kFunction,
    label: 'Function',
    inputType: 'select',
    event: 'change',
    callUpdate: true,
    options: SQRT_FUNCTION_OPTIONS,
  },
];
//=============================================================================
const MINMAX_FIELDS: FieldDef[] = [
  {
    key: FieldNames.kFunction,
    label: 'Function',
    inputType: 'select',
    event: 'change',
    callUpdate: true,
    options: [
      { value: 'min', label: 'min' },
      { value: 'max', label: 'max' },
    ],
  },
  {
    key: FieldNames.kSumInputs,
    label: 'Number of input ports',
    inputType: 'text',
    event: 'change',
    callUpdate: true,
    coerce: (el) => {
      const raw = el.value.trim();
      const ok = /^\d+$/.test(raw) && Number(raw) >= 1;
      el.setCustomValidity(ok ? '' : 'Enter a number of inputs (1 reduces the elements).');
      if (!ok) {
        el.reportValidity();
        throw new Error('Invalid MinMax inputs');
      }
      return raw;
    },
  },
];
//=============================================================================
export function renderMath(block: Block, deps: BlockPanelDeps): boolean {
  if (block.type === 'Product') {
    renderGenericFieldsPanel(
      deps.inspectorBody,
      block,
      deps,
      [
        {
          key: 'Multiplication',
          label: 'Multiplication',
          inputType: 'select',
          event: 'change',
          callUpdate: true,
          options: [
            { value: 'Element-wise(.*)', label: 'Element-wise (.*)' },
            { value: 'Matrix(*)', label: 'Matrix (*)' },
          ],
          coerce: (el) => {
            if (el.value !== 'Matrix(*)' && !parseProductInputs(block.params?.Inputs ?? 3)) {
              el.value = String(block.params?.Multiplication ?? 'Element-wise(.*)');
              el.setCustomValidity('A single input divides only in matrix mode.');
              el.reportValidity();
              throw new Error('Invalid product inputs for element-wise mode');
            }
            el.setCustomValidity('');
            return el.value;
          },
        },
        {
          key: FieldNames.kSumInputs,
          label: 'Inputs (* and /, or count)',
          inputType: 'text',
          event: 'change',
          callUpdate: true,
          coerce: (el) => {
            const raw = el.value.trim();
            const parsed = parseProductInputs(raw, block.params?.Multiplication === 'Matrix(*)');
            el.setCustomValidity(
              parsed ? '' : 'Enter a valid number of inputs or a sequence of * and /.'
            );
            if (!parsed) {
              el.reportValidity();
              throw new Error('Invalid product inputs');
            }
            return /^\d+$/.test(raw) ? parsed.count : raw;
          },
        },
      ],
      { [FieldNames.kSumInputs]: 3, Multiplication: 'Element-wise(.*)' }
    );
    return true;
  }
  const text = STATIC_PANELS[String(block.type)];
  if (text) {
    renderStaticInspectorPanel(deps.inspectorBody, text);
    return true;
  }

  if (block.type === 'Bias') {
    renderGenericFieldsPanel(deps.inspectorBody, block, deps, BIAS_FIELDS, {
      [FieldNames.kBias]: block.params?.[FieldNames.kBias] ?? 1,
    });
    return true;
  }

  if (block.type === 'Fcn') {
    renderGenericFieldsPanel(deps.inspectorBody, block, deps, USER_FUNC_FIELDS, {
      [FieldNames.kExpr]: block.params?.[FieldNames.kExpr] ?? 'u',
    });
    return true;
  }

  if (block.type === 'Math') {
    renderGenericFieldsPanel(deps.inspectorBody, block, deps, MATH_FUNCTION_FIELDS, {
      [FieldNames.kFunction]: block.params?.[FieldNames.kFunction] ?? 'exp',
    });
    return true;
  }

  if (block.type === 'MinMax') {
    renderGenericFieldsPanel(deps.inspectorBody, block, deps, MINMAX_FIELDS, {
      [FieldNames.kFunction]: block.params?.[FieldNames.kFunction] ?? 'min',
      [FieldNames.kSumInputs]: String(block.params?.[FieldNames.kSumInputs] ?? '1'),
    });
    return true;
  }

  if (block.type === 'Trigonometry') {
    renderGenericFieldsPanel(deps.inspectorBody, block, deps, TRIG_FIELDS, {
      [FieldNames.kFunction]: block.params?.[FieldNames.kFunction] ?? 'sin',
    });
    return true;
  }

  if (block.type === 'Rounding') {
    renderGenericFieldsPanel(deps.inspectorBody, block, deps, ROUNDING_FIELDS, {
      [FieldNames.kOperator]: block.params?.[FieldNames.kOperator] ?? 'floor',
    });
    return true;
  }

  if (block.type === 'Sqrt') {
    renderGenericFieldsPanel(deps.inspectorBody, block, deps, SQRT_FIELDS, {
      [FieldNames.kFunction]: block.params?.[FieldNames.kFunction] ?? 'sqrt',
    });
    return true;
  }

  return false;
}
//=============================================================================
try {
  registerRenderer(renderMath);
} catch (e) {}
//=============================================================================
