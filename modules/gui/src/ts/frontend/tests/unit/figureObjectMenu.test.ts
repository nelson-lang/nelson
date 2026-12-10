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
import { objectMenuRequest, objectMenuTarget } from '../../src/panels/figureObjectMenu';
//=============================================================================
describe('object context menus', () => {
  it('asks for the menu at the drawn pixel of the pointer, from the bottom', () => {
    const rect = { left: 10, top: 20, width: 200, height: 150 };
    expect(objectMenuRequest({ width: 400, height: 300 }, rect, 60, 50)).toEqual({
      action: 'objectmenu',
      x: 100,
      y: 240,
    });
  });
  it('reads the menu the engine answered, nothing without one', () => {
    const answer = {
      menu: { menuHandle: 7, objectHandle: 9, items: [{ handle: 8, text: 'Line item' }] },
    };
    expect(objectMenuTarget(answer)).toEqual({
      items: [{ handle: 8, text: 'Line item' }],
      menuHandle: 7,
      objectHandle: 9,
    });
    expect(objectMenuTarget({ menu: null })).toBeNull();
    expect(objectMenuTarget(null)).toBeNull();
  });
});
//=============================================================================
