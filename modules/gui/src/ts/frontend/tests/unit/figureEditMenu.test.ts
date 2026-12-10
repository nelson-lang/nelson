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
import {
  editMenuAnswer,
  editMenuColorRequest,
  editMenuFontRequest,
  editMenuRequest,
  editMenuStep,
  editMenuTextRequest,
  type EditMenuAnswer,
} from '../../src/panels/figureEditMenu';
//=============================================================================
const ANSWER: EditMenuAnswer = {
  items: [
    { handle: 1, text: 'Cut' },
    { handle: 2, text: 'Color...' },
    {
      handle: -5,
      text: 'Line Width',
      children: [
        { handle: 3, text: '0.5' },
        { handle: 4, text: '1.0', checked: true },
      ],
    },
    { handle: 5, text: 'Font...' },
    { handle: 6, text: 'Edit' },
    { handle: 7, text: 'Close Figure' },
  ],
  ops: [
    { kind: 'edit', value: 'cut' },
    { kind: 'color', property: 'Color', value: '#ff8000' },
    { kind: 'set', values: { LineWidth: 0.5 } },
    { kind: 'set', values: { LineWidth: 1 } },
    {
      kind: 'font',
      value: { FontName: 'Arial', FontSize: 10, FontWeight: 'bold', FontAngle: 'normal' },
    },
    { kind: 'text', value: 'abc' },
    { kind: 'close' },
  ],
};
//=============================================================================
describe('the context menu of the plot edit mode', () => {
  it('asks for the menu at the drawn pixel of the pointer, from the bottom', () => {
    const rect = { left: 10, top: 20, width: 200, height: 150 };
    expect(editMenuRequest({ width: 400, height: 300 }, rect, 60, 50)).toEqual({
      action: 'editmenu',
      x: 100,
      y: 240,
    });
  });
  it('translates the entries, submenus included, and refuses an empty menu', () => {
    const answer = editMenuAnswer(ANSWER, (text) => `<${text}>`);
    expect(answer?.items[2].text).toBe('<Line Width>');
    expect(answer?.items[2].children?.[1]).toEqual({ handle: 4, text: '<1.0>', checked: true });
    expect(answer?.ops).toHaveLength(7);
    expect(editMenuAnswer({ items: [], ops: [] }, (text) => text)).toBeNull();
    expect(editMenuAnswer(null, (text) => text)).toBeNull();
  });
  it('turns an entry into a request, a value to ask for or the closing', () => {
    expect(editMenuStep(ANSWER, 1)).toEqual({
      kind: 'request',
      request: { action: 'edit', item: 'cut' },
    });
    expect(editMenuStep(ANSWER, 3)).toEqual({
      kind: 'request',
      request: { action: 'edit', item: 'menuop', op: { kind: 'set', values: { LineWidth: 0.5 } } },
    });
    expect(editMenuStep(ANSWER, 2)).toEqual({ kind: 'color', property: 'Color', value: '#ff8000' });
    expect(editMenuStep(ANSWER, 5)?.kind).toBe('font');
    expect(editMenuStep(ANSWER, 6)).toEqual({ kind: 'text', value: 'abc' });
    expect(editMenuStep(ANSWER, 7)).toEqual({ kind: 'close' });
    expect(editMenuStep(ANSWER, 99)).toBeNull();
  });
  it('gives the color, the font and the text chosen in the page', () => {
    expect(editMenuColorRequest('EdgeColor', '#ff0000')).toEqual({
      action: 'edit',
      item: 'menuop',
      op: { kind: 'set', values: { EdgeColor: [1, 0, 0] } },
    });
    expect(
      editMenuFontRequest({ family: 'Georgia', size: 14, bold: true, italic: false }).op
    ).toEqual({
      kind: 'set',
      values: { FontName: 'Georgia', FontSize: 14, FontWeight: 'bold', FontAngle: 'normal' },
    });
    expect(editMenuTextRequest('a').op).toEqual({ kind: 'set', values: { String: 'a' } });
  });
});
//=============================================================================
