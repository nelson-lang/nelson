//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { functionRenderer, trigFunctionResizer, mathFunctionResizer } from './blocks';
import { applyBlockTypeLabels } from '../../render/block/renderer-block-label-types';
import { instancePortCount } from '../../blocks/port-rebuild';
const ns = 'http://www.w3.org/2000/svg';
function helpers() {
  return {
    createSvgElement: (tag: string, attrs: Record<string, unknown>, content?: string) => {
      const el = document.createElementNS(ns, tag);
      Object.entries(attrs).forEach(([k, v]) => el.setAttribute(k, String(v)));
      if (content) el.textContent = content;
      return el;
    },
  };
}
test('function blocks display the configured function and update on edit', () => {
  const group = document.createElementNS(ns, 'g');
  const block: any = {
    type: 'Math',
    width: 80,
    height: 80,
    params: { Function: 'square' },
    group,
  };
  functionRenderer(block, helpers());
  expect(group.querySelector('.nf-function-symbol')?.textContent).toBe('u²');
  block.params.Function = 'reciprocal';
  applyBlockTypeLabels(block, {});
  expect(group.querySelector('.nf-function-symbol')?.textContent).toBe('1/u');
  const trig: any = {
    type: 'Trigonometry',
    width: 80,
    height: 80,
    params: { Function: 'sin' },
    group: document.createElementNS(ns, 'g'),
  };
  functionRenderer(trig, helpers());
  expect(trig.group.textContent).toBe('sin');
  trig.params.Function = 'cos';
  applyBlockTypeLabels(trig, {});
  expect(trig.group.textContent).toBe('cos');
});
test('function selection and actual port counts remain consistent', () => {
  const trig: any = { type: 'Trigonometry', params: { Function: 'sincos' } };
  trigFunctionResizer(trig);
  expect(instancePortCount(trig)).toEqual({
    inputs: trig.dynamicInputs.length,
    outputs: trig.dynamicOutputs.length,
  });
  const math: any = { type: 'Math', params: { Function: 'pow' } };
  mathFunctionResizer(math);
  expect(instancePortCount(math)).toEqual({
    inputs: math.dynamicInputs.length,
    outputs: math.dynamicOutputs.length,
  });
});
