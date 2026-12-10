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
  CONTROL_BUTTON_DOWN_ACTION,
  controlForButtonDown,
} from '../../src/panels/figureControlPress';
import type { UIControl } from '../../src/rpc/types';
//=============================================================================
const control = (handle: number, extra: Partial<UIControl> = {}): UIControl =>
  ({
    handle,
    style: 'pushbutton',
    x: 10,
    y: 10,
    w: 100,
    h: 30,
    enabled: true,
    ...extra,
  } as UIControl);
//=============================================================================
describe('controlForButtonDown', () => {
  it('runs ButtonDownFcn on a right press', () => {
    expect(controlForButtonDown([control(1)], 20, 20, 2)?.handle).toBe(1);
  });
  it('leaves a left press on an enabled control to its Callback', () => {
    expect(controlForButtonDown([control(1)], 20, 20, 0)).toBeNull();
  });
  it('runs ButtonDownFcn on a left press when Enable is off or inactive', () => {
    expect(controlForButtonDown([control(1, { enabled: false })], 20, 20, 0)?.handle).toBe(1);
    expect(controlForButtonDown([control(2, { inactive: true })], 20, 20, 0)?.handle).toBe(2);
  });
  it('takes the top-most control and ignores presses outside', () => {
    const controls = [control(1, { enabled: false }), control(2, { x: 50 })];
    expect(controlForButtonDown(controls, 60, 20, 2)?.handle).toBe(2);
    // the enabled control on top takes the left press as a click
    expect(controlForButtonDown(controls, 60, 20, 0)).toBeNull();
    expect(controlForButtonDown(controls, 20, 20, 0)?.handle).toBe(1);
    expect(controlForButtonDown(controls, 500, 20, 2)).toBeNull();
    expect(controlForButtonDown(controls, 20, 20, 1)).toBeNull();
  });
  it('names the action for the engine', () => {
    expect(JSON.parse(CONTROL_BUTTON_DOWN_ACTION)).toEqual({ buttonDown: true });
  });
});
//=============================================================================
