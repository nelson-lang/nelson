//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { UIControl } from '../rpc/types';
//=============================================================================
// The uicontrol whose ButtonDownFcn a press runs, if any: the top-most control
// under the point (stage pixels, top-left origin) for a right press, or for a
// left press when the control is disabled or inactive. A left press on an
// enabled control is a click and runs its Callback instead. The page sends no
// event for a disabled or inactive control, so the press is found by its box.
export function controlForButtonDown(
  controls: readonly UIControl[],
  x: number,
  y: number,
  button: number
): UIControl | null {
  if (button !== 0 && button !== 2) return null;
  for (let i = controls.length - 1; i >= 0; i--) {
    const c = controls[i];
    if (x < c.x || x > c.x + c.w || y < c.y || y > c.y + c.h) continue;
    if (button === 2 || !c.enabled || c.inactive) return c;
    return null;
  }
  return null;
}
//=============================================================================
// The action text that asks the engine to run ButtonDownFcn; the value carries
// the button (1 left, 3 right).
export const CONTROL_BUTTON_DOWN_ACTION = JSON.stringify({ buttonDown: true });
//=============================================================================
