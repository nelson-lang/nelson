//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useRef } from 'react';
import { noteFigureInput } from './figureInputLatency';
import type {
  MouseEvent as ReactMouseEvent,
  RefObject,
  WheelEvent as ReactWheelEvent,
} from 'react';
import { rpc } from '../rpc/client';
import {
  createFigureMouseSender,
  createFigureScrollSender,
  figureMouseEventPayload,
  wheelNotches,
  type FigureMouseAction,
  type FigureMouseEventResult,
} from './figureMouseEvents';
//=============================================================================
type StageSize = { width: number; height: number } | null;
const isDrawing = (event: ReactMouseEvent) =>
  (event.target as HTMLElement | null)?.tagName === 'CANVAS';
// Pointer over the figure: the engine updates CurrentPoint and runs the
// WindowButton*Fcn callbacks. Motion is reported over the whole figure, as in
// the native window; clicks on uicontrols stay with the controls.
// Returns the handlers to spread on the stage element.
export function useFigureMouse(
  handle: number,
  stageRef: RefObject<HTMLElement | null>,
  size: StageSize,
  ownsWheel: () => boolean = () => false
) {
  const sender = useRef<ReturnType<typeof createFigureMouseSender> | null>(null);
  if (!sender.current) {
    sender.current = createFigureMouseSender((payload) => {
      noteFigureInput(payload.handle);
      return rpc<FigureMouseEventResult>('figure.mouseEvent', payload);
    });
  }
  const scrollSender = useRef<ReturnType<typeof createFigureScrollSender> | null>(null);
  if (!scrollSender.current) {
    scrollSender.current = createFigureScrollSender((payload) =>
      rpc<FigureMouseEventResult>('figure.mouseEvent', payload)
    );
  }
  const send = (action: FigureMouseAction, event: MouseEvent | ReactMouseEvent) => {
    const stage = stageRef.current;
    if (!stage || !size) return;
    const rect = stage.getBoundingClientRect();
    sender.current?.(figureMouseEventPayload(handle, action, event, rect, size.width, size.height));
  };
  const onMouseDown = (event: ReactMouseEvent) => {
    if (!isDrawing(event)) return;
    send('press', event);
    // Like a native window, the figure keeps the pointer until the release, even
    // outside the stage. A focus loss ends the gesture without a release.
    const detach = () => {
      window.removeEventListener('mousemove', move);
      window.removeEventListener('mouseup', up);
      window.removeEventListener('blur', cancel);
    };
    const move = (ev: MouseEvent) => send('motion', ev);
    const up = (ev: MouseEvent) => {
      detach();
      send('release', ev);
    };
    const cancel = () => {
      detach();
      send('cancel', event);
    };
    window.addEventListener('mousemove', move);
    window.addEventListener('mouseup', up);
    window.addEventListener('blur', cancel);
  };
  // Entering and leaving only update the internal state of the engine.
  const onMouseEnter = (event: ReactMouseEvent) => send('enter', event);
  const onMouseLeave = (event: ReactMouseEvent) => send('leave', event);
  const onMouseMove = (event: ReactMouseEvent) => {
    if (event.buttons === 0) send('motion', event);
  };
  // The wheel reaches WindowScrollWheelFcn when the figure defines it.
  const onWheel = (event: ReactWheelEvent) => {
    const stage = stageRef.current;
    if (!stage || !size || !ownsWheel()) return;
    const rect = stage.getBoundingClientRect();
    const { action: _action, ...base } = figureMouseEventPayload(
      handle,
      'scroll',
      event,
      rect,
      size.width,
      size.height
    );
    scrollSender.current?.(
      base,
      wheelNotches(event.deltaY, event.deltaMode),
      wheelNotches(event.deltaX, event.deltaMode)
    );
  };
  return { onMouseDown, onMouseMove, onMouseEnter, onMouseLeave, onWheel };
}
//=============================================================================
