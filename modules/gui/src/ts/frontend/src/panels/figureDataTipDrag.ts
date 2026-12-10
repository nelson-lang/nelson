//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { DataTipPoint, MenuNode, RotatableAxes } from '../rpc/types';
import { figureHistoryGroup } from './figureHistory';
//=============================================================================
// A press within this many CSS pixels of the point of a data tip grabs the tip.
export const DATA_TIP_HIT_RADIUS = 6;
//=============================================================================
// The data tip whose point is nearest the pointer, within the hit radius. The tip
// points are normalized top-origin fractions of the figure, as the axes rects.
export function dataTipAt(
  axes: RotatableAxes[] | undefined,
  rect: Pick<DOMRect, 'left' | 'top' | 'width' | 'height'>,
  clientX: number,
  clientY: number
): DataTipPoint | null {
  let best: DataTipPoint | null = null;
  let bestDistance = DATA_TIP_HIT_RADIUS;
  for (const axis of axes ?? []) {
    if (axis.interactive === false || axis.datatips === false) continue;
    for (const tip of axis.dataTips ?? []) {
      const distance = Math.hypot(
        rect.left + tip.x * rect.width - clientX,
        rect.top + tip.y * rect.height - clientY
      );
      if (distance <= bestDistance) {
        bestDistance = distance;
        best = tip;
      }
    }
  }
  return best;
}
//=============================================================================
// The data tip a right click opens the menu of: the one whose point is under the
// pointer, else the one whose box is (the last drawn, on top, when boxes overlap).
export function dataTipMenuTargetAt(
  axes: RotatableAxes[] | undefined,
  rect: Pick<DOMRect, 'left' | 'top' | 'width' | 'height'>,
  clientX: number,
  clientY: number
): DataTipPoint | null {
  return dataTipAt(axes, rect, clientX, clientY) ?? dataTipBoxAt(axes, rect, clientX, clientY);
}
//=============================================================================
// The data tip whose box of rows is under the pointer (the last drawn, on top, when
// boxes overlap).
export function dataTipBoxAt(
  axes: RotatableAxes[] | undefined,
  rect: Pick<DOMRect, 'left' | 'top' | 'width' | 'height'>,
  clientX: number,
  clientY: number
): DataTipPoint | null {
  const x = (clientX - rect.left) / rect.width;
  const y = (clientY - rect.top) / rect.height;
  let onBox: DataTipPoint | null = null;
  for (const axis of axes ?? []) {
    if (axis.interactive === false || axis.datatips === false) continue;
    for (const tip of axis.dataTips ?? []) {
      const box = tip.box;
      if (box && x >= box[0] && x <= box[0] + box[2] && y >= box[1] && y <= box[1] + box[3]) {
        onBox = tip;
      }
    }
  }
  return onBox;
}
//=============================================================================
// The tip created or moved last: the Delete key takes it away.
export function currentDataTip(axes: RotatableAxes[] | undefined): DataTipPoint | null {
  for (const axis of axes ?? []) {
    const tip = axis.dataTips?.find((candidate) => candidate.current);
    if (tip) return tip;
  }
  return null;
}
//=============================================================================
// Menu of a data tip: delete the tip, or every tip of the figure.
const DATA_TIP_MENU_DELETE = 1;
const DATA_TIP_MENU_DELETE_ALL = 2;
export function dataTipMenuItems(label: (key: string) => string): MenuNode[] {
  return [
    { handle: DATA_TIP_MENU_DELETE, text: label('Delete Data Tip') },
    { handle: DATA_TIP_MENU_DELETE_ALL, text: label('Delete All Data Tips') },
  ];
}
// The engine request of an entry of that menu, for the tip it was opened on.
export function dataTipMenuRequest(
  item: number,
  tip: number
): { action: 'deletetip'; tip: number } | { action: 'deletealltips' } {
  return item === DATA_TIP_MENU_DELETE_ALL
    ? { action: 'deletealltips' }
    : { action: 'deletetip', tip };
}
//=============================================================================
// The corner of its point a tip's box is dropped at: on the side of the point where
// the pointer is released.
export type DataTipLocation = 'northeast' | 'northwest' | 'southeast' | 'southwest';
export function dataTipLocationAt(
  tip: DataTipPoint,
  rect: Pick<DOMRect, 'left' | 'top' | 'width' | 'height'>,
  clientX: number,
  clientY: number
): DataTipLocation {
  const north = clientY <= rect.top + tip.y * rect.height;
  const east = clientX >= rect.left + tip.x * rect.width;
  return `${north ? 'north' : 'south'}${east ? 'east' : 'west'}` as DataTipLocation;
}
//=============================================================================
// A drag of the box of a tip moves the box to another corner of its point, where the
// pointer is released; a click that does not move leaves it.
export function startDataTipLabelDrag(
  tip: DataTipPoint,
  rect: Pick<DOMRect, 'left' | 'top' | 'width' | 'height'>,
  press: { clientX: number; clientY: number },
  place: (request: { action: 'tiplocation'; tip: number; location: DataTipLocation }) => unknown
): () => void {
  const onUp = (event: MouseEvent) => {
    detach();
    if (Math.hypot(event.clientX - press.clientX, event.clientY - press.clientY) < 3) return;
    place({
      action: 'tiplocation',
      tip: tip.handle,
      location: dataTipLocationAt(tip, rect, event.clientX, event.clientY),
    });
  };
  const detach = () => window.removeEventListener('mouseup', onUp);
  window.addEventListener('mouseup', onUp);
  return detach;
}
//=============================================================================
// Drags a data tip along its chart: each move asks the engine for the point of the
// chart nearest the pointer, one request at a time, the latest position winning.
// x and y are figure pixels from the bottom-left corner, as a pick reads them.
export function startDataTipDrag(
  tip: DataTipPoint,
  rect: Pick<DOMRect, 'left' | 'top' | 'width' | 'height'>,
  size: { width: number; height: number },
  move: (request: {
    action: 'movetip';
    tip: number;
    x: number;
    y: number;
    historyGroup: string;
  }) => Promise<unknown>
): () => void {
  // the moves of one drag make one undo step
  const historyGroup = figureHistoryGroup();
  let pending: { x: number; y: number } | null = null;
  let inFlight = false;
  const flush = () => {
    if (inFlight || !pending) return;
    const next = pending;
    pending = null;
    inFlight = true;
    void move({ action: 'movetip', tip: tip.handle, x: next.x, y: next.y, historyGroup }).finally(
      () => {
        inFlight = false;
        flush();
      }
    );
  };
  const onMove = (event: MouseEvent) => {
    if (rect.width <= 0 || rect.height <= 0) return;
    pending = {
      x: ((event.clientX - rect.left) / rect.width) * size.width,
      y: size.height - ((event.clientY - rect.top) / rect.height) * size.height,
    };
    flush();
  };
  const detach = () => {
    window.removeEventListener('mousemove', onMove);
    window.removeEventListener('mouseup', detach);
  };
  window.addEventListener('mousemove', onMove);
  window.addEventListener('mouseup', detach);
  return detach;
}
//=============================================================================
