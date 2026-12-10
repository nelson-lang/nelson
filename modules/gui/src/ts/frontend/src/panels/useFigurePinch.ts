//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useEffect, useRef } from 'react';
import type { RefObject } from 'react';
import type { FigureDisplayListResult } from '../rpc/types';
import { createFigurePinch } from './figurePinch';
import { createFigureTouchMouse } from './figureTouchMouse';
import type { FigureLocalHost } from './figureNavigationSession';
//=============================================================================
export function useFigurePinch(
  handle: number,
  stageRef: RefObject<HTMLElement | null>,
  dl: FigureDisplayListResult | null,
  selectAxes: (handle: number) => void,
  action: (request: Record<string, unknown>) => Promise<unknown>,
  host?: FigureLocalHost
) {
  const options = useRef({ dl, selectAxes, action });
  options.current = { dl, selectAxes, action };
  const ready = !!dl;
  useEffect(() => {
    const stage = stageRef.current;
    if (!stage || !ready) return;
    const pinch = createFigurePinch({
      stage,
      axes: () => options.current.dl?.rotatableAxes,
      selectAxes: (h) => options.current.selectAxes(h),
      action: (request) => options.current.action(request),
      zoomMode: () => options.current.dl?.interactionMode?.mode === 'zoom',
      host,
    });
    // one finger or a pen drives the mouse gestures, two fingers pinch
    const touch = createFigureTouchMouse();
    stage.addEventListener('pointerdown', touch.down);
    stage.addEventListener('pointermove', touch.move);
    stage.addEventListener('pointerup', touch.up);
    stage.addEventListener('pointercancel', touch.up);
    stage.addEventListener('pointerdown', pinch.down);
    stage.addEventListener('pointermove', pinch.move, { passive: false });
    stage.addEventListener('pointerup', pinch.up);
    stage.addEventListener('pointercancel', pinch.up);
    return () => {
      pinch.dispose();
      touch.dispose();
      stage.removeEventListener('pointerdown', touch.down);
      stage.removeEventListener('pointermove', touch.move);
      stage.removeEventListener('pointerup', touch.up);
      stage.removeEventListener('pointercancel', touch.up);
      stage.removeEventListener('pointerdown', pinch.down);
      stage.removeEventListener('pointermove', pinch.move);
      stage.removeEventListener('pointerup', pinch.up);
      stage.removeEventListener('pointercancel', pinch.up);
    };
  }, [handle, stageRef, ready, host]);
}
//=============================================================================
