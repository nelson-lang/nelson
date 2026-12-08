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
import type { MenuNode } from '../../src/rpc/types';
import { canvasContextMenu } from '../../src/panels/figureAxes';
import { reuseStableDisplayListParts } from '../../src/panels/figureDisplayListReuse';
//=============================================================================
const overlay = { left: 0, top: 0, width: 200, height: 100 };
const figureItems: MenuNode[] = [{ handle: 30, text: 'Figure item' }];
const axesItems: MenuNode[] = [{ handle: 40, text: 'Axes item' }];
const axesMenus = [
  {
    handle: 5,
    rect: [0.5, 0, 0.5, 1] as [number, number, number, number],
    contextMenu: axesItems,
    contextMenuHandle: 41,
  },
];
//=============================================================================
describe('canvasContextMenu', () => {
  it('opens the menu of the axes under the pointer', () => {
    const target = canvasContextMenu(
      { contextMenu: figureItems, contextMenuHandle: 31, axesContextMenus: axesMenus },
      1,
      overlay,
      150,
      50
    );
    expect(target).toEqual({ items: axesItems, menuHandle: 41, objectHandle: 5 });
  });

  it('falls back to the figure menu outside any axes', () => {
    const target = canvasContextMenu(
      { contextMenu: figureItems, contextMenuHandle: 31, axesContextMenus: axesMenus },
      1,
      overlay,
      50,
      50
    );
    expect(target).toEqual({ items: figureItems, menuHandle: 31, objectHandle: 1 });
  });

  it('reports a figure menu without items, so its opening callback still runs', () => {
    const target = canvasContextMenu({ contextMenuHandle: 31 }, 1, overlay, 50, 50);
    expect(target).toEqual({ items: [], menuHandle: 31, objectHandle: 1 });
  });

  it('opens nothing when neither the figure nor the axes has a menu', () => {
    expect(canvasContextMenu({}, 1, overlay, 50, 50)).toBeNull();
  });

  it('keeps the menus of a compact frame that does not resend them', () => {
    const current = {
      handle: 1,
      width: 200,
      height: 100,
      primitives: [],
      controls: [],
      contextMenu: figureItems,
      contextMenuHandle: 31,
      axesContextMenus: axesMenus,
    };
    const next = { handle: 1, width: 200, height: 100, primitives: [] };
    const merged = reuseStableDisplayListParts(current, next);
    expect(merged.contextMenuHandle).toBe(31);
    expect(merged.axesContextMenus).toEqual(axesMenus);
  });
});
//=============================================================================
