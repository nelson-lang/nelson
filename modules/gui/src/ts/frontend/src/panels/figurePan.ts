//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { MouseEvent as ReactMouseEvent } from 'react';
import type { FigureDisplayListResult } from '../rpc/types';
import { pickRotatableAxes } from './figureAxes';
import { figureHistoryGroup } from './figureHistory';
import { createFigureNavigationSession, type FigureLocalHost } from './figureNavigationSession';
//=============================================================================
interface PanOptions {
  dl: FigureDisplayListResult;
  axesHandle: number;
  selectAxes: (handle: number) => void;
  action: (request: Record<string, unknown>) => Promise<void>;
  cancelDrag: { current: (() => void) | null };
  // Draws each step at once; without it the page waits for the engine frames.
  host?: FigureLocalHost;
}
//=============================================================================
export function startFigurePan(event: ReactMouseEvent, options: PanOptions) {
  if (event.button !== 0) return;
  event.preventDefault();
  startFigurePanAt(
    event.currentTarget.getBoundingClientRect(),
    event.clientX,
    event.clientY,
    options
  );
}
//=============================================================================
// Begin a pan gesture from an explicit origin inside the stage rectangle, so the
// modeless default handler can start it only once a press turns into a drag.
export function startFigurePanAt(
  rect: { left: number; top: number; width: number; height: number },
  originX: number,
  originY: number,
  options: PanOptions
) {
  options.cancelDrag.current?.();
  const picked = pickRotatableAxes(options.dl.rotatableAxes, rect, originX, originY);
  const axesHandle = picked?.handle ?? options.axesHandle;
  const width = rect.width * (picked?.rect[2] ?? 1);
  const height = rect.height * (picked?.rect[3] ?? 1);
  if (width <= 0 || height <= 0) return;
  if (axesHandle) options.selectAxes(axesHandle);
  let x = originX,
    y = originY,
    shownX = x,
    shownY = y;
  let frame: number | null = null;
  // The whole drag is one undo step.
  const session = createFigureNavigationSession({
    host: options.host,
    axesHandle,
    action: options.action,
    common: { historyGroup: figureHistoryGroup() },
    onFailure: () => cancel(),
  });
  // The page moves the picture at once; the engine follows with merged requests.
  const show = () => {
    const dx = x - shownX,
      dy = y - shownY;
    shownX = x;
    shownY = y;
    session.pan(dx, dy, width, height);
  };
  const move = (next: MouseEvent) => {
    x = next.clientX;
    y = next.clientY;
    if (frame === null)
      frame = requestAnimationFrame(() => {
        frame = null;
        show();
      });
  };
  const detach = () => {
    window.removeEventListener('mousemove', move);
    window.removeEventListener('mouseup', up);
    window.removeEventListener('blur', blur);
    if (frame !== null) cancelAnimationFrame(frame);
    frame = null;
    if (options.cancelDrag.current === cancel) options.cancelDrag.current = null;
  };
  const cancel = () => {
    detach();
    session.cancel();
  };
  const finish = () => {
    detach();
    show();
    // Queue the remaining delta now, before a subsequent Fit or view edit.
    session.flush();
  };
  const up = (next: MouseEvent) => {
    x = next.clientX;
    y = next.clientY;
    finish();
  };
  const blur = () => finish();
  options.cancelDrag.current = cancel;
  window.addEventListener('mousemove', move);
  window.addEventListener('mouseup', up);
  window.addEventListener('blur', blur);
}
//=============================================================================
