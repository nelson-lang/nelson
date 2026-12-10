//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The one layer of the window marks over a figure: the bands of zoom and brush, the
// grips, the hover. It covers the stage, takes no pointer event, and is not part of
// the figure: no export or copy draws it (they are drawn by the engine).
//=============================================================================
export const FIGURE_OVERLAY_CLASS = 'figure-panel__overlay';
//=============================================================================
// The overlay of the stage that holds `from` (a layer of a mode, the stage itself);
// `from` when there is none, so a band still shows.
export function figureOverlayOf(from: HTMLElement): HTMLElement {
  let stage: HTMLElement | null = from;
  while (stage) {
    const overlay = stage.querySelector<HTMLElement>(`:scope > .${FIGURE_OVERLAY_CLASS}`);
    if (overlay) return overlay;
    stage = stage.parentElement;
  }
  return from;
}
//=============================================================================
