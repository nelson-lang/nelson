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
import { figureKeyEventPayload, referenceKeyName } from '../../src/panels/figureKeyEvents';
//=============================================================================
describe('referenceKeyName', () => {
  it('names letters in lower case whatever shift', () => {
    expect(referenceKeyName({ key: 'a', code: 'KeyA' })).toBe('a');
    expect(referenceKeyName({ key: 'A', code: 'KeyA' })).toBe('a');
  });
  it('names digits and punctuation by their key, not the shifted character', () => {
    expect(referenceKeyName({ key: '!', code: 'Digit1' })).toBe('1');
    expect(referenceKeyName({ key: '_', code: 'Minus' })).toBe('hyphen');
    expect(referenceKeyName({ key: '?', code: 'Slash' })).toBe('slash');
    expect(referenceKeyName({ key: '"', code: 'Quote' })).toBe('quote');
  });
  it('names the navigation and editing keys', () => {
    const cases: Array<[string, string]> = [
      ['ArrowLeft', 'leftarrow'],
      ['ArrowRight', 'rightarrow'],
      ['ArrowUp', 'uparrow'],
      ['ArrowDown', 'downarrow'],
      ['Escape', 'escape'],
      ['Enter', 'return'],
      [' ', 'space'],
      ['Backspace', 'backspace'],
      ['Delete', 'delete'],
      ['PageUp', 'pageup'],
      ['Shift', 'shift'],
      ['Control', 'control'],
      ['F5', 'f5'],
      ['F12', 'f12'],
    ];
    for (const [key, name] of cases) expect(referenceKeyName({ key })).toBe(name);
  });
  it('names the numeric keypad', () => {
    expect(referenceKeyName({ key: '7', code: 'Numpad7' })).toBe('numpad7');
    expect(referenceKeyName({ key: '+', code: 'NumpadAdd' })).toBe('add');
    expect(referenceKeyName({ key: 'Enter', code: 'NumpadEnter' })).toBe('return');
    expect(referenceKeyName({ key: 'ArrowUp', code: 'Numpad8' })).toBe('uparrow');
  });
  it('names the system key by platform', () => {
    expect(referenceKeyName({ key: 'Meta' })).toBe('windows');
    expect(referenceKeyName({ key: 'Meta' }, true)).toBe('command');
  });
});
//=============================================================================
describe('figureKeyEventPayload', () => {
  it('keeps the typed character and the key name apart', () => {
    const payload = figureKeyEventPayload(
      3,
      { key: 'A', code: 'KeyA', shiftKey: true, ctrlKey: false, altKey: false, metaKey: false },
      true
    );
    expect(payload).toEqual({
      handle: 3,
      pressed: true,
      character: 'A',
      key: 'a',
      shift: true,
      control: false,
      alt: false,
      meta: false,
    });
  });
  it('sends no character for a named key', () => {
    const payload = figureKeyEventPayload(
      1,
      { key: 'ArrowLeft', shiftKey: false, ctrlKey: false, altKey: false, metaKey: false },
      false
    );
    expect(payload.character).toBe('');
    expect(payload.key).toBe('leftarrow');
  });
});
//=============================================================================
