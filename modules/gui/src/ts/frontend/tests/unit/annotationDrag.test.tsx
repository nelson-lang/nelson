//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act } from 'react';
import { createRoot } from 'react-dom/client';
import { afterEach, expect, it, vi } from 'vitest';
import {
  annotationAt,
  annotationHandles,
  draggedPosition,
  gripCursor,
} from '../../src/panels/annotationDragModel';
import type { FigureAnnotationShape } from '../../src/panels/annotationDragModel';
import { useAnnotationDrag } from '../../src/panels/useAnnotationDrag';
//=============================================================================
const box: FigureAnnotationShape = { handle: 1, kind: 'box', position: [0.2, 0.7, 0.2, 0.1] };
const arrow: FigureAnnotationShape = { handle: 2, kind: 'line', position: [0.6, 0.3, 0.1, 0.2] };
//=============================================================================
afterEach(() => {
  vi.unstubAllGlobals();
  document.body.innerHTML = '';
});
//=============================================================================
it('finds the annotation and the grip under the pointer', () => {
  const at = (px: number, py: number) => {
    const hit = annotationAt([box, arrow], 1000, 500, px, py);
    return hit && [hit.shape.handle, hit.grip];
  };
  // the box spans x 200..400, y 100..150 from the top
  expect(at(300, 125)).toEqual([1, 'move']);
  expect(at(201, 149)).toEqual([1, 'sw']);
  expect(at(399, 101)).toEqual([1, 'ne']);
  expect(at(300, 101)).toEqual([1, 'n']);
  expect(at(201, 125)).toEqual([1, 'w']);
  expect(at(450, 125)).toBeNull();
  // the arrow goes from (600, 350) to (700, 250)
  expect(at(600, 350)).toEqual([2, 'start']);
  expect(at(698, 252)).toEqual([2, 'end']);
  expect(at(652, 300)).toEqual([2, 'move']);
  expect(at(680, 330)).toBeNull();
  expect(annotationAt(undefined, 1000, 500, 300, 125)).toBeNull();
});
//=============================================================================
it('takes a text arrow by its text', () => {
  // text from x 540..600, y 340..360 from the top, left of the tail at (600, 350)
  const textArrow: FigureAnnotationShape = {
    ...arrow,
    handle: 3,
    textBox: [0.54, 0.28, 0.06, 0.04],
  };
  const hit = annotationAt([textArrow], 1000, 500, 560, 352);
  expect(hit && [hit.shape.handle, hit.grip]).toEqual([3, 'move']);
  expect(annotationAt([textArrow], 1000, 500, 530, 352)).toBeNull();
});
//=============================================================================
it('moves, stretches and turns over', () => {
  const move = draggedPosition([0.2, 0.7, 0.2, 0.1], 'move', 0.1, -0.1);
  expect(move.map((v) => +v.toFixed(12))).toEqual([0.3, 0.6, 0.2, 0.1]);
  const end = draggedPosition([0.6, 0.3, 0.1, 0.2], 'end', 0.1, 0);
  expect(end.map((v) => +v.toFixed(12))).toEqual([0.6, 0.3, 0.2, 0.2]);
  const start = draggedPosition([0.6, 0.3, 0.1, 0.2], 'start', -0.1, 0.1);
  expect(start.map((v) => +v.toFixed(12))).toEqual([0.5, 0.4, 0.2, 0.1]);
  const ne = draggedPosition([0.2, 0.7, 0.2, 0.1], 'ne', 0.1, 0.05);
  expect(ne.map((v) => +v.toFixed(12))).toEqual([0.2, 0.7, 0.3, 0.15]);
  // the south west corner dragged past the north east one
  const over = draggedPosition([0.2, 0.7, 0.2, 0.1], 'sw', 0.3, 0.2);
  expect(over.map((v) => +v.toFixed(12))).toEqual([0.4, 0.8, 0.1, 0.1]);
  // a side moves one edge only
  const east = draggedPosition([0.2, 0.7, 0.2, 0.1], 'e', 0.1, 0.3);
  expect(east.map((v) => +v.toFixed(12))).toEqual([0.2, 0.7, 0.3, 0.1]);
  const south = draggedPosition([0.2, 0.7, 0.2, 0.1], 's', 0.3, -0.05);
  expect(south.map((v) => +v.toFixed(12))).toEqual([0.2, 0.65, 0.2, 0.15]);
  expect(gripCursor('n')).toBe('ns-resize');
  expect(gripCursor('w')).toBe('ew-resize');
  expect(gripCursor('move')).toBe('move');
  expect(gripCursor('ne')).toBe('nesw-resize');
});
//=============================================================================
it('lists eight handles on a box and two on a line', () => {
  const grips = annotationHandles(box).map(([grip]) => grip);
  expect(grips).toEqual(['sw', 'se', 'nw', 'ne', 's', 'n', 'w', 'e']);
  expect(
    annotationHandles(arrow).map((h) => h.map((v) => (typeof v === 'number' ? +v.toFixed(12) : v)))
  ).toEqual([
    ['start', 0.6, 0.3],
    ['end', 0.7, 0.5],
  ]);
});
//=============================================================================
it('drags an annotation and leaves a click alone', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  const place = vi.fn();
  const select = vi.fn();
  const remove = vi.fn();
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  let taken: boolean[] = [];
  function Stage() {
    const drag = useAnnotationDrag({ shapes: [box, arrow], enabled: true, place, select, remove });
    return (
      <div
        data-stage
        style={{ cursor: drag.cursor }}
        onMouseDownCapture={(event) => {
          taken.push(drag.down(event));
        }}
        onMouseMoveCapture={drag.hover}
      >
        {drag.preview}
      </div>
    );
  }
  act(() => root.render(<Stage />));
  const stage = host.querySelector('[data-stage]') as HTMLElement;
  stage.getBoundingClientRect = () =>
    ({ left: 0, top: 0, width: 1000, height: 500, right: 1000, bottom: 500 } as DOMRect);
  const fire = (target: EventTarget, type: string, x: number, y: number, buttons = 0) =>
    act(() => {
      target.dispatchEvent(
        new MouseEvent(type, { bubbles: true, clientX: x, clientY: y, button: 0, buttons })
      );
    });
  fire(stage, 'mousemove', 300, 125);
  expect(stage.style.cursor).toBe('move');
  // a click: nothing placed
  fire(stage, 'mousedown', 300, 125, 1);
  fire(window, 'mouseup', 300, 125);
  expect(place).not.toHaveBeenCalled();
  // a drag: outline while moving, position on release
  fire(stage, 'mousedown', 300, 125, 1);
  fire(window, 'mousemove', 400, 175, 1);
  expect(host.querySelector('.figure-annotation-preview rect')).not.toBeNull();
  fire(window, 'mouseup', 400, 175);
  expect(place).toHaveBeenCalledTimes(1);
  const [handle, position] = place.mock.calls[0];
  expect(handle).toBe(1);
  expect(position.map((v: number) => +v.toFixed(12))).toEqual([0.3, 0.6, 0.2, 0.1]);
  expect(host.querySelector('.figure-annotation-preview')).toBeNull();
  // the press selected the box
  expect(select.mock.calls[0]).toEqual([1]);
  // a press elsewhere is left to the view, with nothing selected to clear
  taken = [];
  select.mockClear();
  fire(stage, 'mousedown', 900, 450, 1);
  expect(taken).toEqual([false]);
  expect(select).not.toHaveBeenCalled();
  act(() => root.unmount());
});
//=============================================================================
it('shows the handles of the selected annotation and deletes it with the Delete key', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  const select = vi.fn();
  const remove = vi.fn();
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  let shapes = [{ ...box, selected: true }, arrow];
  function Stage() {
    const drag = useAnnotationDrag({ shapes, enabled: true, place: vi.fn(), select, remove });
    return (
      <div
        data-stage
        tabIndex={0}
        onKeyDown={(event) => {
          drag.key(event);
        }}
        onMouseDownCapture={(event) => {
          drag.down(event);
        }}
      >
        {drag.preview}
      </div>
    );
  }
  act(() => root.render(<Stage />));
  const stage = host.querySelector('[data-stage]') as HTMLElement;
  stage.getBoundingClientRect = () =>
    ({ left: 0, top: 0, width: 1000, height: 500, right: 1000, bottom: 500 } as DOMRect);
  const handles = host.querySelectorAll<HTMLElement>('.figure-annotation-handles span');
  expect(handles.length).toBe(8);
  // the south west corner of the box sits at 20 % from the left, 30 % from the top
  const sw = [...handles].find((h) => h.dataset.grip === 'sw')!;
  expect(sw.style.left).toBe('20%');
  expect(parseFloat(sw.style.top)).toBeCloseTo(30, 9);
  // a press elsewhere clears the selection
  act(() => {
    stage.dispatchEvent(
      new MouseEvent('mousedown', { bubbles: true, clientX: 900, clientY: 450, button: 0 })
    );
  });
  expect(select.mock.calls).toEqual([[0]]);
  act(() => {
    stage.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'Delete' }));
  });
  expect(remove.mock.calls).toEqual([[[1]]]);
  // nothing selected: Delete is left to the data tips
  shapes = [box, arrow];
  act(() => root.render(<Stage />));
  expect(host.querySelector('.figure-annotation-handles')).toBeNull();
  act(() => {
    stage.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'Delete' }));
  });
  expect(remove).toHaveBeenCalledTimes(1);
  act(() => root.unmount());
});
//=============================================================================
