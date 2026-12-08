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
//=============================================================================
let minMax: any;
beforeAll(async () => {
  const br = (await import('../../app/blocks-registry.js')).default;
  minMax = br.getDefinitions()['MinMax'];
});
//=============================================================================
function makeHelpers() {
  const createSvgElement = vi.fn((tag: string, attrs: any, text?: string) => {
    const el = document.createElement('div');
    if (text) el.textContent = text;
    return el;
  });
  return { createSvgElement } as any;
}
//=============================================================================
describe('MinMax block', () => {
  test('renders the selected function', () => {
    const helpers = makeHelpers();
    const g = document.createElement('div');
    const block: any = {
      type: 'MinMax',
      group: g,
      width: 80,
      height: 80,
      params: { Function: 'max' },
    };
    minMax.render(block, helpers);
    expect(helpers.createSvgElement).toHaveBeenCalled();
    expect(g.textContent).toContain('max');
  });

  test('shows min by default', () => {
    const helpers = makeHelpers();
    const g = document.createElement('div');
    const block: any = { type: 'MinMax', group: g, width: 80, height: 80, params: {} };
    minMax.render(block, helpers);
    expect(g.textContent).toContain('min');
  });

  test.each([
    ['1', 1],
    ['2', 2],
    ['3', 3],
  ])('Inputs %s gives %i input ports', (inputs, expected) => {
    const block: any = { type: 'MinMax', params: { Inputs: inputs } };
    minMax.resize(block);
    expect(block.dynamicInputs).toHaveLength(expected);
    expect(block.dynamicOutputs).toHaveLength(1);
  });
});
//=============================================================================
