//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { RotatableAxes } from '../rpc/types';
//=============================================================================
// Depth (px) of the band of an x ruler (its ticks and labels) under or over the plot
// box, and of a y ruler beside it.
export const X_RULER_BAND = 30;
export const Y_RULER_BAND = 45;
//=============================================================================
// The axes whose x or y ruler lies under the point, when a drag of that ruler pans
// that dimension alone (rulerPan).
export function hitAxesRuler(
  axes: RotatableAxes[] | undefined,
  overlay: { left: number; top: number; width: number; height: number },
  clientX: number,
  clientY: number
): { axis: RotatableAxes; dimension: 'x' | 'y' } | null {
  if (!axes || overlay.width <= 0 || overlay.height <= 0) return null;
  const px = clientX - overlay.left;
  const py = clientY - overlay.top;
  // the axes drawn last, on top, first
  for (let index = axes.length - 1; index >= 0; index--) {
    const axis = axes[index];
    if (!axis.rulerPan || !axis.rulers) continue;
    const left = axis.rect[0] * overlay.width;
    const top = axis.rect[1] * overlay.height;
    const right = left + axis.rect[2] * overlay.width;
    const bottom = top + axis.rect[3] * overlay.height;
    const side = axis.rulers;
    if (axis.rulerPan.includes('x') && side.x && px >= left && px <= right) {
      const below = side.x === 'bottom' && py > bottom && py <= bottom + X_RULER_BAND;
      const above = side.x === 'top' && py < top && py >= top - X_RULER_BAND;
      if (below || above) return { axis, dimension: 'x' };
    }
    if (axis.rulerPan.includes('y') && side.y && py >= top && py <= bottom) {
      const before = side.y === 'left' && px < left && px >= left - Y_RULER_BAND;
      const after = side.y === 'right' && px > right && px <= right + Y_RULER_BAND;
      if (before || after) return { axis, dimension: 'y' };
    }
  }
  return null;
}
//=============================================================================
