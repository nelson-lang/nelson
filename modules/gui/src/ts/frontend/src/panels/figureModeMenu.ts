//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { MenuNode } from '../rpc/types';
//=============================================================================
// The right click of the zoom, pan and rotation modes: the engine says whether the
// zoom inverts it (RightClickAction 'InverseZoom') or gives the ContextMenu of the mode
// object; otherwise the page shows the menu of the mode below.
export type FigureMode = 'zoom' | 'pan' | 'rotate';
export interface ModeMenuAnswer {
  inverse?: boolean;
  menuHandle?: number;
  items?: MenuNode | MenuNode[];
}
type Motion = 'horizontal' | 'vertical' | 'both';
//=============================================================================
export const MODE_MENU_ZOOM_OUT = 1;
const RESTORE = 2;
const MOTIONS: Motion[] = ['both', 'horizontal', 'vertical'];
const MOTION_BASE = 10;
const VIEWS: [number, number][] = [
  [0, 90],
  [0, 0],
  [90, 0],
];
const VIEW_BASE = 20;
//=============================================================================
// jsonencode gives a single element as the element itself.
export function menuNodes(items: MenuNode | MenuNode[] | undefined): MenuNode[] {
  if (!items) return [];
  return (Array.isArray(items) ? items : [items]).map((item) =>
    item.children ? { ...item, children: menuNodes(item.children) } : item
  );
}
//=============================================================================
// The menu of a mode, its current motion checked.
export function modeMenuItems(
  mode: FigureMode,
  motion: Motion,
  label: (key: string) => string
): MenuNode[] {
  const restore = { handle: RESTORE, text: label('Restore view') };
  if (mode === 'rotate') {
    const views = [label('Go to X-Y view'), label('Go to X-Z view'), label('Go to Y-Z view')];
    return [
      restore,
      ...views.map((text, k) => ({ handle: VIEW_BASE + k, text, separator: k === 0 })),
    ];
  }
  const texts =
    mode === 'zoom'
      ? [label('Unconstrained Zoom'), label('Horizontal Zoom'), label('Vertical Zoom')]
      : [label('Unconstrained Pan'), label('Horizontal Pan'), label('Vertical Pan')];
  const options: MenuNode = {
    handle: MOTION_BASE - 1,
    text: mode === 'zoom' ? label('Zoom Options') : label('Pan Options'),
    separator: true,
    children: MOTIONS.map((value, k) => ({
      handle: MOTION_BASE + k,
      text: texts[k],
      checked: value === motion || undefined,
    })),
  };
  return mode === 'zoom'
    ? [{ handle: MODE_MENU_ZOOM_OUT, text: label('Zoom out') }, restore, options]
    : [restore, options];
}
//=============================================================================
// The engine request of an entry of that menu, in the axes it was opened on; focus
// is the point of the click in fractions of the axes box, from the top left.
export function modeMenuRequest(
  mode: FigureMode,
  item: number,
  axesHandle: number,
  focus: [number, number]
): Record<string, unknown> | null {
  if (item === MODE_MENU_ZOOM_OUT) {
    return { action: 'zoom', axesHandle, factor: 0.5, focusXFrac: focus[0], focusYFrac: focus[1] };
  }
  if (item === RESTORE) return { action: 'restore', axesHandle };
  if (item >= MOTION_BASE && item < MOTION_BASE + MOTIONS.length) {
    return { action: 'modemotion', mode, axesHandle, motion: MOTIONS[item - MOTION_BASE] };
  }
  if (item >= VIEW_BASE && item < VIEW_BASE + VIEWS.length) {
    const [azimuth, elevation] = VIEWS[item - VIEW_BASE];
    return { action: 'view', axesHandle, azimuth, elevation };
  }
  return null;
}
//=============================================================================
