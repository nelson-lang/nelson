//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, test } from 'vitest';
import { fieldsFromParamSpecs } from './param-spec-fields.js';
//=============================================================================
describe('inspector fields from paramSpecs', () => {
  test('an enum parameter is a list of its values, the other kinds are text', () => {
    const fields = fieldsFromParamSpecs({
      Operator: { kind: 'enum', values: ['AND', 'OR'] },
      Gain: { kind: 'expression' },
      Tag: { kind: 'string' },
    });
    expect(fields.map((f) => [f.key, f.inputType, f.event])).toEqual([
      ['Operator', 'select', 'change'],
      ['Gain', 'text', 'change'],
      ['Tag', 'text', 'change'],
    ]);
    // An edit redraws the block: the operator sets the ports and the icon text.
    expect(fields.every((f) => f.callUpdate === true)).toBe(true);
    expect(fields[0].options).toEqual([
      { value: 'AND', label: 'AND' },
      { value: 'OR', label: 'OR' },
    ]);
  });

  test('a value outside the list stays visible', () => {
    const [field] = fieldsFromParamSpecs(
      { Operator: { kind: 'enum', values: ['AND', 'OR'] } },
      { Operator: 'and' }
    );
    expect(field.options?.map((o) => o.value)).toEqual(['and', 'AND', 'OR']);
  });

  test('a boolean parameter is a checkbox', () => {
    const [field] = fieldsFromParamSpecs({ ShowTickLabels: { kind: 'boolean' } });
    expect([field.key, field.inputType, field.event]).toEqual([
      'ShowTickLabels',
      'checkbox',
      'change',
    ]);
  });

  test('an unknown kind gives no field', () => {
    expect(fieldsFromParamSpecs({ X: { kind: 'other' } as never })).toEqual([]);
  });
});
//=============================================================================
