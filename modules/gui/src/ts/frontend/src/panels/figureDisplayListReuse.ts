//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { FigureDisplayListResult } from '../rpc/types';
//=============================================================================
export function reuseStableDisplayListParts(
  current: FigureDisplayListResult | null,
  next: FigureDisplayListResult
): FigureDisplayListResult {
  if (current && next.controls === undefined) {
    return {
      ...next,
      controls: current.controls,
      menus: next.menus ?? current.menus,
      defaultMenus: next.defaultMenus ?? current.defaultMenus,
      defaultMenuTree: next.defaultMenuTree ?? current.defaultMenuTree,
      toolbars: next.toolbars ?? current.toolbars,
      contextMenu: next.contextMenu ?? current.contextMenu,
      contextMenuHandle: next.contextMenuHandle ?? current.contextMenuHandle,
      axesContextMenus: next.axesContextMenus ?? current.axesContextMenus,
      controlLayoutWidth: next.controlLayoutWidth ?? current.controlLayoutWidth,
      controlLayoutHeight: next.controlLayoutHeight ?? current.controlLayoutHeight,
      theme: next.theme ?? current.theme,
    };
  }
  if (
    !current?.layoutSignature ||
    !next.layoutSignature ||
    current.layoutSignature !== next.layoutSignature ||
    current.width !== next.width ||
    current.height !== next.height
  ) {
    return next;
  }
  return {
    ...next,
    controls: current.controls,
    menus: current.menus,
    defaultMenuTree: current.defaultMenuTree,
    contextMenu: current.contextMenu,
    contextMenuHandle: current.contextMenuHandle,
    axesContextMenus: current.axesContextMenus,
    controlLayoutWidth: current.controlLayoutWidth,
    controlLayoutHeight: current.controlLayoutHeight,
  };
}
//=============================================================================
// A frame pushed before this page held one names no controls and no menus: the bars
// of the figure, and the room they leave to its drawing area, are not known yet.
export function hasFigureLayout(displayList: FigureDisplayListResult | null): boolean {
  return displayList?.controls !== undefined;
}
//=============================================================================
