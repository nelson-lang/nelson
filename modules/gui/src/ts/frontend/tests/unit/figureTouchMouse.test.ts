//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, expect, it } from 'vitest';
import { createFigureTouchMouse } from '../../src/panels/figureTouchMouse';
//=============================================================================
afterEach(() => {
  document.body.innerHTML = '';
});
//=============================================================================
function pointer(type: string, init: Partial<PointerEventInit> & { pointerType: string }) {
  // jsdom has no PointerEvent constructor everywhere: a mouse event carries the fields
  const event = new MouseEvent(type, { bubbles: true, cancelable: true, ...init });
  for (const [key, value] of Object.entries({
    pointerId: init.pointerId ?? 1,
    pointerType: init.pointerType,
    isPrimary: init.isPrimary ?? true,
  })) {
    Object.defineProperty(event, key, { value });
  }
  return event as unknown as PointerEvent;
}
//=============================================================================
function setup() {
  const layer = document.createElement('div');
  layer.className = 'figure-panel__pan';
  document.body.append(layer);
  const seen: string[] = [];
  for (const type of ['mousedown', 'mousemove', 'mouseup']) {
    window.addEventListener(type, (event) => {
      const mouse = event as MouseEvent;
      seen.push(`${type} ${mouse.clientX} ${mouse.button} ${mouse.buttons}`);
    });
  }
  return { layer, seen, touch: createFigureTouchMouse() };
}
//=============================================================================
it('replays a one-finger drag as a mouse drag, the browser mouse events left out', () => {
  const { layer, seen, touch } = setup();
  const down = pointer('pointerdown', { pointerType: 'touch', clientX: 10 });
  layer.dispatchEvent(down);
  touch.down(down);
  expect(down.defaultPrevented).toBe(true);
  touch.move(pointer('pointermove', { pointerType: 'touch', clientX: 20 }));
  touch.up(pointer('pointerup', { pointerType: 'touch', clientX: 30 }));
  expect(seen).toEqual(['mousedown 10 0 1', 'mousemove 20 0 1', 'mouseup 30 0 0']);
});
//=============================================================================
it('ends the drag when a second finger comes, and leaves the mouse alone', () => {
  const { layer, seen, touch } = setup();
  const down = pointer('pointerdown', { pointerType: 'touch', clientX: 10 });
  Object.defineProperty(down, 'target', { value: layer });
  touch.down(down);
  const second = pointer('pointerdown', {
    pointerType: 'touch',
    pointerId: 2,
    isPrimary: false,
    clientX: 50,
  });
  touch.down(second);
  expect(seen).toEqual(['mousedown 10 0 1', 'mouseup 10 0 0']);
  // the second finger is the pinch's: no drag of its own
  touch.move(pointer('pointermove', { pointerType: 'touch', pointerId: 2, clientX: 60 }));
  const mouse = pointer('pointerdown', { pointerType: 'mouse', clientX: 70 });
  Object.defineProperty(mouse, 'target', { value: layer });
  touch.down(mouse);
  expect(seen).toHaveLength(2);
});
//=============================================================================
it('makes the barrel button of a pen the right button', () => {
  const { layer, seen, touch } = setup();
  const down = pointer('pointerdown', { pointerType: 'pen', button: 2, clientX: 5 });
  Object.defineProperty(down, 'target', { value: layer });
  touch.down(down);
  touch.up(pointer('pointerup', { pointerType: 'pen', clientX: 5 }));
  expect(seen).toEqual(['mousedown 5 2 2', 'mouseup 5 2 0']);
});
//=============================================================================
