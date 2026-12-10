//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { FigureDisplayListResult, MenuNode, RotatableAxes } from '../rpc/types';
//=============================================================================
export function pickRotatableAxes(
  axes: RotatableAxes[] | undefined,
  overlay: { left: number; top: number; width: number; height: number },
  clientX: number,
  clientY: number
): RotatableAxes | null {
  return hitFigureAxes(axes, overlay, clientX, clientY) ?? axes?.[0] ?? null;
}
//=============================================================================
export function hitFigureAxes<T extends { rect: [number, number, number, number] }>(
  axes: T[] | undefined,
  overlay: { left: number; top: number; width: number; height: number },
  clientX: number,
  clientY: number
): T | null {
  if (!axes || axes.length === 0) {
    return null;
  }
  if (overlay.width <= 0 || overlay.height <= 0) {
    return null;
  }
  const fx = (clientX - overlay.left) / overlay.width;
  const fy = (clientY - overlay.top) / overlay.height;
  // the axes come in the order they are drawn: the last one is on top, and an
  // inset over a larger axes takes the gesture
  for (let index = axes.length - 1; index >= 0; index--) {
    const candidate = axes[index];
    const [left, top, w, h] = candidate.rect;
    if (fx >= left && fx <= left + w && fy >= top && fy <= top + h) {
      return candidate;
    }
  }
  return null;
}
//=============================================================================
// What a right click on the figure canvas opens: the context menu of the axes
// under the pointer, else the figure one. `menuHandle` is the uicontextmenu
// whose opening runs ContextMenuOpeningFcn, `objectHandle` the object it opens on.
export function canvasContextMenu(
  dl: Pick<FigureDisplayListResult, 'contextMenu' | 'contextMenuHandle' | 'axesContextMenus'>,
  figureHandle: number,
  overlay: { left: number; top: number; width: number; height: number },
  clientX: number,
  clientY: number
): { items: MenuNode[]; menuHandle?: number; objectHandle: number } | null {
  const axis = hitFigureAxes(dl.axesContextMenus, overlay, clientX, clientY);
  if (axis) {
    return {
      items: axis.contextMenu,
      menuHandle: axis.contextMenuHandle,
      objectHandle: axis.handle,
    };
  }
  if (dl.contextMenuHandle === undefined && !dl.contextMenu?.length) {
    return null;
  }
  return {
    items: dl.contextMenu ?? [],
    menuHandle: dl.contextMenuHandle,
    objectHandle: figureHandle,
  };
}
//=============================================================================
// Whether the wheel or a pinch may zoom an axes: not when its InteractionOptions
// turn zoom off, nor when its default interactions are off outside zoom mode, nor
// in zoom mode when the mode is not allowed in it.
export function axesZoomAllowed(axis: RotatableAxes, zoomMode: boolean): boolean {
  if (zoomMode && axis.modeAllowed === false) return false;
  // ax.Interactions without a zoom interaction: the wheel zooms in zoom mode only
  if (!zoomMode && axis.wheelZoom === false) return false;
  return axis.zoom !== false && (axis.interactive !== false || zoomMode);
}
//=============================================================================
