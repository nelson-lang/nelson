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
import builtinRegistry from '../../app/blocks-registry.js';
import { logicResizer } from './blocks';
import { _resetIconCache } from '../icon-cache.js';
//=============================================================================
const renderers: Record<string, any> = Object.fromEntries(
  Object.entries(builtinRegistry.getDefinitions()).map(([k, v]) => [k, (v as any)?.render])
);
//=============================================================================
function svgHelpers() {
  return {
    createSvgElement: (tagName: string, attrs?: Record<string, unknown>, content?: string) => {
      const el = document.createElementNS('http://www.w3.org/2000/svg', tagName);
      Object.entries(attrs || {}).forEach(([k, v]) => el.setAttribute(k, String(v)));
      if (content) el.textContent = content;
      return el;
    },
  };
}
//=============================================================================
describe('logic/blocks', () => {
  test('exports expected renderer keys', () => {
    expect(renderers).toBeDefined();
    const keys = Object.keys(renderers);
    expect(keys).toEqual(
      expect.arrayContaining(['Logic', 'CompareToConstant', 'CompareToZero', 'RelationalOperator'])
    );
    ['Logic', 'CompareToConstant', 'CompareToZero', 'RelationalOperator'].forEach((k) => {
      // @ts-ignore
      expect(typeof renderers[k]).toBe('function');
    });
  });

  test('comparison blocks display their configured operator', () => {
    const defs = builtinRegistry.getDefinitions();
    const cases = [
      ['CompareToConstant', '<', '<'],
      ['CompareToZero', '~=', '!='],
      ['RelationalOperator', '<=', '<='],
    ];

    for (const [type, operator, expected] of cases) {
      // The first icon request starts the sprite load, which defers later
      // overlays; each case renders from a cold cache, synchronously.
      _resetIconCache();
      const group = document.createElementNS('http://www.w3.org/2000/svg', 'g');
      defs[type].render(
        {
          id: type,
          type,
          group,
          width: 100,
          height: 80,
          params: { Operator: operator, relop: operator },
        },
        svgHelpers()
      );
      expect(group.querySelector('text.logic-expression-display')?.textContent).toContain(expected);
    }
  });

  test('the logical operator block writes its operator over the shared icon', () => {
    const defs = builtinRegistry.getDefinitions();
    for (const operator of ['AND', 'OR', 'NAND', 'NOR', 'XOR', 'NXOR', 'NOT']) {
      _resetIconCache();
      const group = document.createElementNS('http://www.w3.org/2000/svg', 'g');
      const block = {
        id: 'g',
        type: 'Logic',
        group,
        width: 80,
        height: 80,
        params: { Operator: operator },
      };
      defs['Logic'].render(block, svgHelpers());
      // a second render (a parameter edit) updates the same text
      defs['Logic'].render(block, svgHelpers());
      const texts = group.querySelectorAll('text.logic-operator-name');
      expect(texts).toHaveLength(1);
      expect(texts[0].textContent).toBe(operator);
    }
  });
});
//=============================================================================
test('loads blocks.ts if present or registry contains logic blocks', async () => {
  const defs = builtinRegistry.getDefinitions();
  expect(defs['Logic']).toBeDefined();
});
//=============================================================================
describe('logic/blocks Logic resizer', () => {
  test.each([
    [{ Operator: 'NOT' }, 1, [40]],
    [{ Operator: 'NOT', Inputs: '3' }, 1, [40]],
    [{ Operator: 'AND' }, 2, [30, 50]],
    [{ Operator: 'OR', Inputs: '3' }, 3, [20, 40, 60]],
    [{}, 2, [30, 50]],
  ])('%o -> %i input ports', (params, count, ys) => {
    const probe: any = { params };
    logicResizer(probe);
    expect(probe.dynamicInputs).toHaveLength(count);
    expect(probe.dynamicInputs.map((p: any) => p.y)).toEqual(ys);
    expect(probe.dynamicOutputs).toEqual([{ x: 80, y: probe.height / 2, side: 'right' }]);
  });

  test('a wide reduction grows the block', () => {
    const probe: any = { params: { Operator: 'XOR', Inputs: 5 } };
    logicResizer(probe);
    expect(probe.height).toBe(120);
    expect(probe.dynamicInputs).toHaveLength(5);
  });
});
//=============================================================================
