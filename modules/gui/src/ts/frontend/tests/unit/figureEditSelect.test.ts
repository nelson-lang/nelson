//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it } from 'vitest';
import {
  createChartDrag,
  editKeyRequest,
  frameHoldsObjects,
  editOpenRequest,
  draggedFrameBox,
  editGestureRequest,
  frameGripCursor,
  frameHitAt,
  framePlaceRequest,
  nudgeOfKey,
} from '../../src/panels/figureEditSelect';
import { figureToolOfMode } from '../../src/panels/useFigureNavigation';
//=============================================================================
describe('editGestureRequest', () => {
  it('turns a short gesture into a click in pixels from the bottom left', () => {
    const request = editGestureRequest(
      { fx: 0.5, fy: 0.25 },
      { fx: 0.501, fy: 0.25 },
      400,
      300,
      false
    );
    expect(request).toEqual({ action: 'edit', item: 'select', x: 200.4, y: 225, extend: false });
  });
  it('turns a drag into a box [x0 x1 y0 y1] with the points it went from and to', () => {
    const request = editGestureRequest(
      { fx: 0.75, fy: 0.5 },
      { fx: 0.25, fy: 0.1 },
      400,
      300,
      true
    );
    expect(request).toEqual({
      action: 'edit',
      item: 'box',
      box: [100, 300, 150, 270],
      press: [300, 150],
      release: [100, 270],
      size: [400, 300],
      extend: true,
    });
  });
  it('maps the plot edit mode to the edit tool', () => {
    expect(figureToolOfMode('plotedit')).toBe('edit');
  });
});
//=============================================================================
describe('selection frames', () => {
  const axes = {
    handle: 7,
    box: [60, 40, 200, 100] as [number, number, number, number],
    sides: true,
    resizable: true,
  };
  const legend = {
    handle: 8,
    box: [180, 50, 60, 20] as [number, number, number, number],
    sides: false,
    resizable: true,
  };
  const text = {
    handle: 9,
    box: [100, 100, 40, 12] as [number, number, number, number],
    sides: false,
    resizable: false,
  };
  it('finds a handle before an inside, the last frame first', () => {
    expect(frameHitAt([axes, legend], 62, 41)).toEqual({ frame: axes, grip: 'nw' });
    expect(frameHitAt([axes, legend], 160, 140)).toEqual({ frame: axes, grip: 's' });
    expect(frameHitAt([axes, legend], 240, 70)).toEqual({ frame: legend, grip: 'se' });
    expect(frameHitAt([axes, legend], 200, 60)).toEqual({ frame: legend, grip: 'move' });
    expect(frameHitAt([axes, legend], 100, 90)).toEqual({ frame: axes, grip: 'move' });
    expect(frameHitAt([axes, legend], 10, 10)).toBeNull();
  });
  it('gives no side handles to a frame without them and none to a text', () => {
    expect(frameHitAt([legend], 210, 50)?.grip).toBe('move');
    expect(frameHitAt([text], 100, 100)).toEqual({ frame: text, grip: 'move' });
  });
  it('leaves a press inside an axes to the engine, which knows its charts', () => {
    expect(frameHoldsObjects(axes)).toBe(true);
    expect(frameHoldsObjects(legend)).toBe(false);
    expect(frameHoldsObjects({ ...text, sides: true })).toBe(false);
  });
  it('moves and resizes a box, keeping a smallest size', () => {
    expect(draggedFrameBox([10, 20, 100, 50], 'move', 5, -3)).toEqual([15, 17, 100, 50]);
    expect(draggedFrameBox([10, 20, 100, 50], 'se', 10, 20)).toEqual([10, 20, 110, 70]);
    expect(draggedFrameBox([10, 20, 100, 50], 'nw', 10, 10)).toEqual([20, 30, 90, 40]);
    expect(draggedFrameBox([10, 20, 100, 50], 'w', 200, 0)).toEqual([106, 20, 4, 50]);
    expect(frameGripCursor('ne')).toBe('nesw-resize');
    expect(frameGripCursor('e')).toBe('ew-resize');
  });
  it('places an object in pixels from the bottom left', () => {
    expect(framePlaceRequest(axes, [70, 40, 200, 100], 400, 300)).toEqual({
      action: 'edit',
      item: 'place',
      handle: 7,
      box: [70, 160, 200, 100],
      from: [60, 160, 200, 100],
      size: [400, 300],
    });
  });
  it('moves the selection one pixel per arrow, y up', () => {
    expect(nudgeOfKey('ArrowUp')).toEqual([0, 1]);
    expect(nudgeOfKey('ArrowLeft')).toEqual([-1, 0]);
    expect(nudgeOfKey('a')).toBeNull();
  });
  it('maps the keys of the mode: delete, arrows, clipboard, undo and redo', () => {
    const key = (k: string, ctrlKey = false, shiftKey = false) =>
      editKeyRequest({ key: k, ctrlKey, metaKey: false, shiftKey }, [400, 300]);
    expect(key('Delete')).toEqual({ action: 'edit', item: 'delete' });
    expect(key('ArrowDown')).toEqual({
      action: 'edit',
      item: 'nudge',
      dx: 0,
      dy: -1,
      size: [400, 300],
    });
    expect(key('z', true)).toEqual({ action: 'undo' });
    expect(key('Z', true, true)).toEqual({ action: 'redo' });
    expect(key('y', true)).toEqual({ action: 'redo' });
    expect(key('c', true)).toEqual({ action: 'edit', item: 'copy' });
    expect(key('x', true)).toEqual({ action: 'edit', item: 'cut' });
    expect(key('v', true)).toEqual({ action: 'edit', item: 'paste' });
    expect(key('a', true)).toBeNull();
    expect(key('a')).toBeNull();
  });
});
//=============================================================================
describe('editOpenRequest', () => {
  it('asks for the properties of the object under a double click, from the bottom', () => {
    const target = {
      getBoundingClientRect: () => ({ left: 10, top: 20, width: 200, height: 150 }),
    };
    const event = { currentTarget: target, clientX: 60, clientY: 50 } as never;
    expect(editOpenRequest(event, { width: 400, height: 300 })).toEqual({
      action: 'edit',
      item: 'open',
      x: 100,
      y: 240,
    });
  });
});
//=============================================================================
describe('createChartDrag', () => {
  it('moves the chart from the press, one step at a time, the latest kept', async () => {
    const sent: Record<string, unknown>[] = [];
    const answers: (() => void)[] = [];
    const action = (request: Record<string, unknown>) => {
      sent.push(request);
      return new Promise<unknown>((resolve) => answers.push(() => resolve({})));
    };
    const drag = createChartDrag([100, 200], [560, 420], action);
    drag.move([110, 205]);
    drag.move([120, 210]);
    drag.move([130, 215]);
    // one request runs; the steps made meanwhile give way to the last one
    expect(sent).toHaveLength(1);
    expect(sent[0]).toMatchObject({ item: 'drag', press: [100, 200], release: [110, 205] });
    answers.shift()!();
    await new Promise((resolve) => setTimeout(resolve, 0));
    expect(sent).toHaveLength(2);
    expect(sent[1]).toMatchObject({ release: [130, 215] });
    const finished = drag.finish([140, 220]);
    answers.shift()!();
    await new Promise((resolve) => setTimeout(resolve, 0));
    expect(sent).toHaveLength(3);
    expect(sent[2]).toMatchObject({ release: [140, 220], done: true });
    answers.shift()!();
    await finished;
    // one undo step for the whole drag
    expect(new Set(sent.map((request) => request.historyGroup)).size).toBe(1);
    expect(sent[0].done).toBeUndefined();
  });
});
//=============================================================================
