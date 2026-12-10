//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// One finger or a pen on a drawing surface of a figure drives the mouse gestures of the
// page (pan, rotate, zoom box, brush, data tips, the callbacks of the figure): the
// browser sends no mouse motion for a touch drag. Its press, motions and release are
// replayed as mouse events, the ones of the browser left out. A second finger hands the
// gesture over to the pinch: the drag ends where the first finger is.
//=============================================================================
import { isFigureDrawingTarget } from './figureShortcuts';
//=============================================================================
interface Drag {
  pointerId: number;
  target: EventTarget;
  button: number;
  clientX: number;
  clientY: number;
}
//=============================================================================
function replay(type: string, drag: Drag, event: PointerEvent | null): void {
  const clientX = event?.clientX ?? drag.clientX;
  const clientY = event?.clientY ?? drag.clientY;
  drag.target.dispatchEvent(
    new MouseEvent(type, {
      bubbles: true,
      cancelable: true,
      clientX,
      clientY,
      screenX: event?.screenX ?? clientX,
      screenY: event?.screenY ?? clientY,
      button: drag.button,
      buttons: type === 'mouseup' ? 0 : drag.button === 2 ? 2 : 1,
      shiftKey: event?.shiftKey ?? false,
      ctrlKey: event?.ctrlKey ?? false,
      altKey: event?.altKey ?? false,
      metaKey: event?.metaKey ?? false,
    })
  );
}
//=============================================================================
export function createFigureTouchMouse() {
  let drag: Drag | null = null;
  const end = (event: PointerEvent | null) => {
    if (!drag) return;
    const ended = drag;
    drag = null;
    replay('mouseup', ended, event);
  };
  const down = (event: PointerEvent) => {
    if (event.pointerType === 'mouse') return;
    if (drag) {
      // a second finger: the pinch takes over
      if (event.pointerType === 'touch' && event.pointerId !== drag.pointerId) end(null);
      return;
    }
    if (!event.isPrimary || !event.target || !isFigureDrawingTarget(event.target)) return;
    // the mouse events of the browser would repeat the press
    event.preventDefault();
    drag = {
      pointerId: event.pointerId,
      target: event.target,
      // a pen barrel button is the right button, the tip and a finger the left one
      button: event.pointerType === 'pen' && event.button === 2 ? 2 : 0,
      clientX: event.clientX,
      clientY: event.clientY,
    };
    replay('mousedown', drag, event);
  };
  const move = (event: PointerEvent) => {
    if (!drag || event.pointerId !== drag.pointerId) return;
    drag.clientX = event.clientX;
    drag.clientY = event.clientY;
    replay('mousemove', drag, event);
  };
  const up = (event: PointerEvent) => {
    if (drag && event.pointerId === drag.pointerId) end(event);
  };
  return { down, move, up, dispose: () => end(null) };
}
//=============================================================================
