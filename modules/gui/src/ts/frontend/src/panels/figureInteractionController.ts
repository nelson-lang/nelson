//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The interaction controller of a figure page: one state machine per figure and
// one priority table that decides which gesture owns a press, in place of the
// order the handlers happen to be attached to the page.
//=============================================================================
export type InteractionState =
  'idle' | 'hover' | 'pressed' | 'dragging' | 'mode' | 'textEdit' | 'blockingInput' | 'cancelled';
//=============================================================================
export type GestureOwner =
  | 'blockingInput'
  | 'textEdit'
  | 'uiControl'
  | 'callback'
  | 'mode'
  | 'editHandle'
  | 'dataTipDrag'
  | 'default';
//=============================================================================
// Highest first. A blocking input (ginput, rbbox...) takes every press, then an
// open text editor, a UI component, a figure or object callback, an explicit
// mode (zoom, pan, rotate, data cursor, brush), the grips of an edited object,
// the drag of a data tip, and last the default interactions of the axes.
export const GESTURE_PRIORITY: readonly GestureOwner[] = [
  'blockingInput',
  'textEdit',
  'uiControl',
  'callback',
  'mode',
  'editHandle',
  'dataTipDrag',
  'default',
];
//=============================================================================
// An owner that is not exclusive receives the press and lets the next owner in
// the table take it too: the figure callbacks run beside the mode or the
// default interaction, as the window does.
export const SHARED_GESTURE_OWNERS: ReadonlySet<GestureOwner> = new Set<GestureOwner>(['callback']);
//=============================================================================
export type GestureClaims = Partial<Record<GestureOwner, () => boolean>>;
//=============================================================================
// Asks each owner in priority order whether it takes the press; the first
// exclusive owner that claims it wins. Shared owners that claim it are listed
// in `shared`. Claims after the winner are not asked.
export function claimGesture(claims: GestureClaims): {
  owner: GestureOwner | null;
  shared: GestureOwner[];
} {
  const shared: GestureOwner[] = [];
  for (const owner of GESTURE_PRIORITY) {
    const claim = claims[owner];
    if (!claim || !claim()) continue;
    if (SHARED_GESTURE_OWNERS.has(owner)) {
      shared.push(owner);
      continue;
    }
    return { owner, shared };
  }
  return { owner: null, shared };
}
//=============================================================================
export type CancelReason = 'escape' | 'blur' | 'pointercancel' | 'lostcapture';
//=============================================================================
export type InteractionSnapshot = {
  state: InteractionState;
  owner: GestureOwner | null;
};
//=============================================================================
// A press that moves less than this many pixels stays a click.
export const DRAG_START_PIXELS = 3;
//=============================================================================
export interface InteractionController {
  snapshot(): InteractionSnapshot;
  setMode(active: boolean): void;
  setTextEdit(active: boolean): void;
  setBlockingInput(active: boolean): void;
  hover(over: boolean): void;
  // a press taken by `owner`; `cancel` ends its gesture without applying it
  press(owner: GestureOwner | null, x: number, y: number, cancel?: () => void): void;
  move(x: number, y: number): void;
  release(): void;
  // ends the current gesture; returns true when there was one
  cancel(reason: CancelReason): boolean;
  lastCancelReason(): CancelReason | null;
}
//=============================================================================
export function createInteractionController(
  onChange?: (snapshot: InteractionSnapshot) => void
): InteractionController {
  let mode = false;
  let textEdit = false;
  let blockingInput = false;
  let over = false;
  let state: InteractionState = 'idle';
  let owner: GestureOwner | null = null;
  let pressX = 0;
  let pressY = 0;
  let cancelGesture: (() => void) | undefined;
  let cancelReason: CancelReason | null = null;
  // the state the controller rests in when no gesture runs
  const rest = (): InteractionState =>
    blockingInput
      ? 'blockingInput'
      : textEdit
        ? 'textEdit'
        : mode
          ? 'mode'
          : over
            ? 'hover'
            : 'idle';
  const inGesture = () => state === 'pressed' || state === 'dragging';
  const set = (next: InteractionState, nextOwner: GestureOwner | null) => {
    if (next === state && nextOwner === owner) return;
    state = next;
    owner = nextOwner;
    onChange?.({ state, owner });
  };
  const settle = () => {
    if (!inGesture()) set(rest(), null);
  };
  return {
    snapshot: () => ({ state, owner }),
    setMode(active) {
      mode = active;
      settle();
    },
    setTextEdit(active) {
      textEdit = active;
      settle();
    },
    setBlockingInput(active) {
      blockingInput = active;
      settle();
    },
    hover(value) {
      over = value;
      settle();
    },
    press(nextOwner, x, y, cancel) {
      pressX = x;
      pressY = y;
      cancelGesture = cancel;
      cancelReason = null;
      set('pressed', nextOwner);
    },
    move(x, y) {
      if (state === 'pressed' && Math.hypot(x - pressX, y - pressY) >= DRAG_START_PIXELS)
        set('dragging', owner);
    },
    release() {
      if (!inGesture()) return;
      cancelGesture = undefined;
      set(rest(), null);
    },
    cancel(reason) {
      if (!inGesture()) return false;
      const cancel = cancelGesture;
      cancelGesture = undefined;
      cancelReason = reason;
      set('cancelled', owner);
      cancel?.();
      set(rest(), null);
      return true;
    },
    lastCancelReason: () => cancelReason,
  };
}
//=============================================================================
