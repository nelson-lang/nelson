//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { FigureActionResult } from '../rpc/figureTypes';
import type { FigureDisplayListResult } from '../rpc/types';
//=============================================================================
type ModeAction = (request: Record<string, unknown>) => Promise<unknown>;
// The gesture of a zoom, pan or rotation mode whose object has a ButtonDownFilter,
// ActionPreCallback or ActionPostCallback: the engine is told of its start (where the
// filter may take the press, and `cancel` then drops the gesture) and of its end.
// Returns the function to call at the end; nothing is sent outside such a mode.
export function startModeGesture(
  dl: FigureDisplayListResult,
  mode: 'zoom' | 'pan' | 'rotate',
  axesHandle: number,
  xFrac: number,
  yFrac: number,
  action: ModeAction,
  cancel: () => void
): () => void {
  if (dl.interactionMode?.mode !== mode || !dl.interactionMode.hooks) return () => undefined;
  let ended = false;
  void action({ action: 'modestart', mode, axesHandle, xFrac, yFrac }).then((answer) => {
    if (!ended && (answer as FigureActionResult | null)?.filtered) cancel();
  });
  return () => {
    if (ended) return;
    ended = true;
    void action({ action: 'modeend', mode, axesHandle });
  };
}
//=============================================================================
