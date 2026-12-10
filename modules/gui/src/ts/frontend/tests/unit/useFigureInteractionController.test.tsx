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
import type { InteractionController } from '../../src/panels/figureInteractionController';
import { useFigureInteractionController } from '../../src/panels/useFigureInteractionController';
//=============================================================================
(globalThis as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
let cleanup: (() => void) | null = null;
afterEach(() => {
  cleanup?.();
  cleanup = null;
});
//=============================================================================
function mount(mode = false): { controller: () => InteractionController } {
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  let current: InteractionController | null = null;
  function Probe() {
    current = useFigureInteractionController({
      handle: 1,
      mode,
      textEdit: false,
      blockingInput: false,
    });
    return null;
  }
  act(() => root.render(<Probe />));
  cleanup = () => {
    act(() => root.unmount());
    host.remove();
  };
  return { controller: () => current as unknown as InteractionController };
}
//=============================================================================
it('follows the window: motion drags, the release ends the gesture', () => {
  const { controller } = mount(true);
  expect(controller().snapshot().state).toBe('mode');
  controller().press('mode', 10, 10);
  window.dispatchEvent(new MouseEvent('mousemove', { clientX: 30, clientY: 10 }));
  expect(controller().snapshot().state).toBe('dragging');
  window.dispatchEvent(new MouseEvent('mouseup'));
  expect(controller().snapshot()).toEqual({ state: 'mode', owner: null });
});
//=============================================================================
it('cancels the gesture on Escape and keeps the key from the page', () => {
  const { controller } = mount();
  const cancel = vi.fn();
  controller().press('default', 0, 0, cancel);
  const escape = new KeyboardEvent('keydown', { key: 'Escape', cancelable: true });
  window.dispatchEvent(escape);
  expect(cancel).toHaveBeenCalledTimes(1);
  expect(escape.defaultPrevented).toBe(true);
  expect(controller().lastCancelReason()).toBe('escape');
  // with no gesture, Escape reaches the page
  const next = new KeyboardEvent('keydown', { key: 'Escape', cancelable: true });
  window.dispatchEvent(next);
  expect(next.defaultPrevented).toBe(false);
});
//=============================================================================
it('cancels the gesture when the window loses the focus or the pointer', () => {
  const { controller } = mount();
  const cancel = vi.fn();
  controller().press('dataTipDrag', 0, 0, cancel);
  window.dispatchEvent(new Event('blur'));
  expect(controller().lastCancelReason()).toBe('blur');
  controller().press('default', 0, 0, cancel);
  window.dispatchEvent(new Event('pointercancel'));
  expect(controller().lastCancelReason()).toBe('pointercancel');
  expect(cancel).toHaveBeenCalledTimes(2);
});
//=============================================================================
it('cancels a running gesture when the panel goes away', () => {
  const { controller } = mount();
  const cancel = vi.fn();
  controller().press('default', 0, 0, cancel);
  cleanup?.();
  cleanup = null;
  expect(cancel).toHaveBeenCalledTimes(1);
});
//=============================================================================
