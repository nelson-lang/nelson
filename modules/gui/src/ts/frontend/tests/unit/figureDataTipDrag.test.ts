//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, expect, it, vi } from 'vitest';
import {
  currentDataTip,
  dataTipAt,
  dataTipMenuItems,
  dataTipMenuRequest,
  dataTipMenuTargetAt,
  startDataTipDrag,
  startDataTipLabelDrag,
  dataTipLocationAt,
  dataTipBoxAt,
} from '../../src/panels/figureDataTipDrag';
import { figureShortcut } from '../../src/panels/figureShortcuts';
import type { RotatableAxes } from '../../src/rpc/types';
//=============================================================================
const rect = { left: 10, top: 20, width: 400, height: 300 };
const axes: RotatableAxes[] = [
  {
    handle: 1,
    rect: [0.1, 0.1, 0.8, 0.8],
    view: [0, 90],
    dataTips: [
      { handle: 11, x: 0.25, y: 0.5 },
      { handle: 12, x: 0.75, y: 0.5, current: true },
    ],
  },
];
//=============================================================================
afterEach(() => {
  vi.restoreAllMocks();
});
//=============================================================================
it('grabs the data tip whose point is under the pointer', () => {
  // tip 11 is drawn at (10 + 100, 20 + 150)
  expect(dataTipAt(axes, rect, 112, 173)?.handle).toBe(11);
  expect(dataTipAt(axes, rect, 310, 170)?.handle).toBe(12);
  expect(dataTipAt(axes, rect, 120, 170)).toBeNull();
  expect(dataTipAt(undefined, rect, 110, 170)).toBeNull();
  // an axes without the data tip gesture keeps its tips in place
  expect(dataTipAt([{ ...axes[0], datatips: false }], rect, 110, 170)).toBeNull();
  expect(dataTipAt([{ ...axes[0], interactive: false }], rect, 110, 170)).toBeNull();
});
//=============================================================================
it('opens the menu of a data tip from its point or its box', () => {
  // tip 11 has its box at [0.26 0.3 0.2 0.15]: (114..194, 110..155) on the page
  const boxed: RotatableAxes[] = [
    {
      ...axes[0],
      dataTips: [
        { handle: 11, x: 0.25, y: 0.5, box: [0.26, 0.3, 0.2, 0.15] },
        { handle: 12, x: 0.75, y: 0.5, box: [0.3, 0.32, 0.2, 0.1] },
      ],
    },
  ];
  expect(dataTipMenuTargetAt(boxed, rect, 112, 173)?.handle).toBe(11);
  expect(dataTipMenuTargetAt(boxed, rect, 120, 150)?.handle).toBe(11);
  // where two boxes overlap, the one drawn last is on top
  expect(dataTipMenuTargetAt(boxed, rect, 150, 125)?.handle).toBe(12);
  expect(dataTipMenuTargetAt(boxed, rect, 300, 250)).toBeNull();
  // the box opens the menu but does not grab the tip for a drag
  expect(dataTipAt(boxed, rect, 120, 150)).toBeNull();
  expect(dataTipMenuTargetAt([{ ...boxed[0], datatips: false }], rect, 120, 150)).toBeNull();
});
//=============================================================================
it('reads the current data tip', () => {
  expect(currentDataTip(axes)?.handle).toBe(12);
  expect(currentDataTip([{ ...axes[0], dataTips: [{ handle: 3, x: 0, y: 0 }] }])).toBeNull();
  expect(currentDataTip(undefined)).toBeNull();
});
//=============================================================================
it('drags a data tip one request at a time, the latest position winning', async () => {
  let release: () => void = () => undefined;
  const move = vi.fn(
    () =>
      new Promise<void>((resolve) => {
        release = resolve;
      })
  );
  const detach = startDataTipDrag(axes[0].dataTips![0], rect, { width: 400, height: 300 }, move);
  window.dispatchEvent(new MouseEvent('mousemove', { clientX: 110, clientY: 170 }));
  window.dispatchEvent(new MouseEvent('mousemove', { clientX: 150, clientY: 170 }));
  window.dispatchEvent(new MouseEvent('mousemove', { clientX: 210, clientY: 120 }));
  expect(move).toHaveBeenCalledTimes(1);
  // x and y are figure pixels from the bottom-left corner
  const first = (move.mock.calls[0] as unknown as [{ historyGroup: string }])[0];
  expect(move).toHaveBeenLastCalledWith({
    action: 'movetip',
    tip: 11,
    x: 100,
    y: 150,
    historyGroup: first.historyGroup,
  });
  release();
  await vi.waitFor(() => expect(move).toHaveBeenCalledTimes(2));
  // every move of the drag belongs to one undo step
  expect(move).toHaveBeenLastCalledWith({
    action: 'movetip',
    tip: 11,
    x: 200,
    y: 200,
    historyGroup: first.historyGroup,
  });
  expect(first.historyGroup).toBeTruthy();
  window.dispatchEvent(new MouseEvent('mouseup'));
  release();
  await Promise.resolve();
  window.dispatchEvent(new MouseEvent('mousemove', { clientX: 300, clientY: 120 }));
  expect(move).toHaveBeenCalledTimes(2);
  detach();
});
//=============================================================================
it('maps the Delete and Backspace keys to deleting the current tip', () => {
  const key = {
    key: 'Delete',
    ctrlKey: false,
    altKey: false,
    metaKey: false,
    repeat: false,
    isComposing: false,
  };
  expect(figureShortcut(key, false)).toBe('deleteTip');
  expect(figureShortcut({ ...key, key: 'Backspace' }, true)).toBe('deleteTip');
  expect(figureShortcut({ ...key, repeat: true }, false)).toBeNull();
});
//=============================================================================
//=============================================================================
it('offers to delete the tip under the pointer or every tip of the figure', () => {
  const items = dataTipMenuItems((key) => `<${key}>`);
  expect(items.map((item) => item.text)).toEqual(['<Delete Data Tip>', '<Delete All Data Tips>']);
  expect(dataTipMenuRequest(items[0].handle, 12)).toEqual({ action: 'deletetip', tip: 12 });
  expect(dataTipMenuRequest(items[1].handle, 12)).toEqual({ action: 'deletealltips' });
});
//=============================================================================
it('drops the box of a tip at the corner of its point where the pointer is released', () => {
  const tip = {
    handle: 7,
    x: 0.5,
    y: 0.5,
    box: [0.5, 0.3, 0.2, 0.2] as [number, number, number, number],
  };
  const box = { left: 0, top: 0, width: 400, height: 300 };
  expect(dataTipLocationAt(tip, box, 300, 100)).toBe('northeast');
  expect(dataTipLocationAt(tip, box, 100, 100)).toBe('northwest');
  expect(dataTipLocationAt(tip, box, 300, 250)).toBe('southeast');
  expect(dataTipLocationAt(tip, box, 100, 250)).toBe('southwest');
  const axesWithTip = [{ handle: 1, rect: [0, 0, 1, 1], view: [0, 90], dataTips: [tip] }] as never;
  expect(dataTipBoxAt(axesWithTip, box, 240, 120)?.handle).toBe(7);
  expect(dataTipBoxAt(axesWithTip, box, 20, 20)).toBeNull();
  const place = vi.fn();
  startDataTipLabelDrag(tip, box, { clientX: 240, clientY: 120 }, place);
  window.dispatchEvent(new MouseEvent('mouseup', { clientX: 120, clientY: 220 }));
  expect(place).toHaveBeenCalledWith({ action: 'tiplocation', tip: 7, location: 'southwest' });
  // a click that does not move leaves the box
  place.mockClear();
  startDataTipLabelDrag(tip, box, { clientX: 240, clientY: 120 }, place);
  window.dispatchEvent(new MouseEvent('mouseup', { clientX: 241, clientY: 120 }));
  expect(place).not.toHaveBeenCalled();
});
//=============================================================================
