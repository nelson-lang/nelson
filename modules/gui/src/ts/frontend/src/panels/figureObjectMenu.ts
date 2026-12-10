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
import { menuNodes } from './figureModeMenu';
//=============================================================================
// The context menu of any graphics object: the engine picks the object under a
// right click and walks up its parents to the first one with a menu.
//=============================================================================
export interface ObjectMenuTarget {
  items: MenuNode[];
  menuHandle?: number;
  objectHandle: number;
}
//=============================================================================
// The request for the menu under (clientX, clientY): the point in the pixels of the
// drawn figure, from the bottom left.
export function objectMenuRequest(
  figure: { width: number; height: number },
  rect: { left: number; top: number; width: number; height: number },
  clientX: number,
  clientY: number
) {
  return {
    action: 'objectmenu',
    x: ((clientX - rect.left) / rect.width) * figure.width,
    y: (1 - (clientY - rect.top) / rect.height) * figure.height,
  };
}
//=============================================================================
// The menu the engine answered, null without one.
export function objectMenuTarget(result: unknown): ObjectMenuTarget | null {
  const menu = (
    result as { menu?: { menuHandle: number; objectHandle: number; items: MenuNode[] } }
  )?.menu;
  if (!menu) return null;
  return {
    items: menuNodes(menu.items),
    menuHandle: menu.menuHandle,
    objectHandle: menu.objectHandle,
  };
}
//=============================================================================
