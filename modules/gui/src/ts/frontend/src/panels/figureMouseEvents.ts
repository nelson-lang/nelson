//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
export type FigureMouseAction =
  | 'press'
  | 'motion'
  | 'release'
  | 'scroll'
  | 'enter'
  | 'leave'
  | 'cancel';
export type FigureMouseEventPayload = {
  handle: number;
  action: FigureMouseAction;
  x: number;
  y: number;
  // Gesture driving the figure SelectionType on a press. button is 0 (left),
  // 1 (middle) or 2 (right), as in the DOM MouseEvent.
  button?: number;
  shiftKey?: boolean;
  ctrlKey?: boolean;
  doubleClick?: boolean;
  // Wheel notches of a 'scroll', positive down and right.
  verticalScrollCount?: number;
  horizontalScrollCount?: number;
};
//=============================================================================
export type FigureMouseEventResult = { ok: boolean; motion?: boolean };
export type FigureSelectionType = 'normal' | 'extend' | 'alt' | 'open';
// Maps a mouse gesture to the figure SelectionType, mirroring the engine
// (resolveSelectionType in GOFigureMouseEvents): a plain left click is
// 'normal', shift-left or the middle button is 'extend', ctrl-left or the right
// button is 'alt', and a double click is 'open'.
export function resolveSelectionType(
  button: number,
  shiftKey: boolean,
  ctrlKey: boolean,
  doubleClick: boolean
): FigureSelectionType {
  if (doubleClick) return 'open';
  if (button === 2) return 'alt';
  if (button === 1) return 'extend';
  if (ctrlKey) return 'alt';
  if (shiftKey) return 'extend';
  return 'normal';
}
//=============================================================================
type Box = Pick<DOMRect, 'left' | 'top' | 'width' | 'height'>;
// Pointer position in figure pixels with a bottom-left origin, as the engine
// expects (figure CurrentPoint). The stage may be CSS-scaled during a resize
// preview, so the client position is mapped through its rendered box.
export function figureMouseEventPayload(
  handle: number,
  action: FigureMouseAction,
  event: Pick<MouseEvent, 'clientX' | 'clientY'> &
    Partial<
      Pick<MouseEvent, 'button' | 'buttons' | 'shiftKey' | 'ctrlKey' | 'metaKey' | 'detail'>
    > & { pointerType?: string },
  box: Box,
  width: number,
  height: number,
  isMac = isMacPlatform()
): FigureMouseEventPayload {
  const x = box.width > 0 ? ((event.clientX - box.left) * width) / box.width : 0;
  const top = box.height > 0 ? ((event.clientY - box.top) * height) / box.height : 0;
  return {
    handle,
    action,
    x,
    y: height - top,
    button: pressedButton(action, event),
    shiftKey: event.shiftKey ?? false,
    // Command-click on macOS is the Control-click of the other systems
    ctrlKey: (event.ctrlKey ?? false) || (isMac && (event.metaKey ?? false)),
    doubleClick: (event.detail ?? 0) >= 2,
  };
}
//=============================================================================
// The button the engine sees: left and right held together act as the middle
// button ('extend'), and a pen tip is the left button (its barrel button stays
// the right one).
function pressedButton(
  action: FigureMouseAction,
  event: Partial<Pick<MouseEvent, 'button' | 'buttons'>> & { pointerType?: string }
): number {
  const button = event.button ?? 0;
  const buttons = event.buttons ?? 0;
  if (action === 'press' && (buttons & 3) === 3) return 1;
  if (event.pointerType === 'pen' && button !== 2) return 0;
  return button;
}
//=============================================================================
function isMacPlatform(): boolean {
  return typeof navigator !== 'undefined' && /Mac/i.test(navigator.platform ?? '');
}
//=============================================================================
// Presses and releases are always sent. Motion is sent only while the figure
// listens to it (the engine answers `motion` on every event), with at most one
// request in flight: the latest position wins. While it does not listen, one
// motion per probe interval checks whether a callback was set since.
export const MOTION_PROBE_INTERVAL_MS = 1000;
export function createFigureMouseSender(
  send: (payload: FigureMouseEventPayload) => Promise<FigureMouseEventResult>,
  now: () => number = () => Date.now()
): (payload: FigureMouseEventPayload) => void {
  let listensToMotion = true;
  let lastProbe = -Infinity;
  let inFlight = false;
  let queued: FigureMouseEventPayload | null = null;
  const learn = (result: FigureMouseEventResult) => {
    if (typeof result?.motion === 'boolean') listensToMotion = result.motion;
  };
  const sendMotion = (payload: FigureMouseEventPayload) => {
    inFlight = true;
    send(payload)
      .then(learn, () => undefined)
      .finally(() => {
        inFlight = false;
        const next = queued;
        queued = null;
        if (next && listensToMotion) sendMotion(next);
      });
  };
  return (payload) => {
    if (payload.action !== 'motion') {
      // a stale motion must not reach the engine after this press or release
      queued = null;
      send(payload).then(learn, () => undefined);
      return;
    }
    if (!listensToMotion) {
      if (inFlight || now() - lastProbe < MOTION_PROBE_INTERVAL_MS) return;
      lastProbe = now();
      sendMotion(payload);
      return;
    }
    if (inFlight) {
      queued = payload;
      return;
    }
    sendMotion(payload);
  };
}
//=============================================================================
// Wheel deltas in notches: a line mode delta counts three lines a notch, a pixel mode
// delta a hundred pixels, a page a notch.
export function wheelNotches(delta: number, deltaMode: number): number {
  if (deltaMode === 1) return delta / 3;
  if (deltaMode === 2) return delta;
  return delta / 100;
}
//=============================================================================
// Wheel over a figure that owns it (WindowScrollWheelFcn): fractions of a notch add up
// until a whole notch is reached, and the notches turned while a request is in flight
// go together in the next one.
export function createFigureScrollSender(
  send: (payload: FigureMouseEventPayload) => Promise<FigureMouseEventResult>
): (
  base: Omit<FigureMouseEventPayload, 'action'>,
  verticalNotches: number,
  horizontalNotches: number
) => void {
  let vertical = 0;
  let horizontal = 0;
  let inFlight = false;
  let last: Omit<FigureMouseEventPayload, 'action'> | null = null;
  const whole = (value: number) => (value < 0 ? Math.ceil(value) : Math.floor(value));
  const flush = () => {
    if (inFlight || !last) return;
    const v = whole(vertical);
    const h = whole(horizontal);
    if (v === 0 && h === 0) return;
    vertical -= v;
    horizontal -= h;
    inFlight = true;
    send({ ...last, action: 'scroll', verticalScrollCount: v, horizontalScrollCount: h })
      .catch(() => undefined)
      .finally(() => {
        inFlight = false;
        flush();
      });
  };
  return (base, verticalNotches, horizontalNotches) => {
    // a turn in the other direction starts again from zero
    if (Math.sign(verticalNotches) * Math.sign(vertical) < 0) vertical = 0;
    if (Math.sign(horizontalNotches) * Math.sign(horizontal) < 0) horizontal = 0;
    vertical += verticalNotches;
    horizontal += horizontalNotches;
    last = base;
    flush();
  };
}
//=============================================================================
