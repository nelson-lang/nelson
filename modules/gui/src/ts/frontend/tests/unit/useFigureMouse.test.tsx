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
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
//=============================================================================
const sent = vi.hoisted(() => [] as Array<{ action: string }>);
vi.mock('../../src/rpc/client', () => ({
  rpc: vi.fn((_method: string, payload: { action: string }) => {
    sent.push(payload);
    return Promise.resolve({ ok: true, motion: true });
  }),
}));
import { useFigureMouse } from '../../src/panels/useFigureMouse';
//=============================================================================
(globalThis as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;
let cleanup: (() => void) | null = null;
beforeEach(() => {
  sent.length = 0;
});
afterEach(() => {
  cleanup?.();
  cleanup = null;
});
//=============================================================================
function mount(): HTMLCanvasElement {
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  let canvas: HTMLCanvasElement | null = null;
  function Stage() {
    const stage = { current: host };
    const handlers = useFigureMouse(1, stage, { width: 400, height: 300 });
    return (
      <div {...handlers}>
        <canvas
          ref={(element) => {
            canvas = element;
          }}
        />
      </div>
    );
  }
  act(() => root.render(<Stage />));
  cleanup = () => {
    act(() => root.unmount());
    host.remove();
  };
  return canvas as unknown as HTMLCanvasElement;
}
//=============================================================================
it('sends enter and leave when the pointer crosses the figure', () => {
  const canvas = mount();
  act(() => {
    canvas.dispatchEvent(new MouseEvent('mouseover', { bubbles: true }));
    canvas.dispatchEvent(new MouseEvent('mouseout', { bubbles: true }));
  });
  expect(sent.map((p) => p.action)).toEqual(['enter', 'leave']);
});

it('keeps the drag outside the stage until the release', () => {
  const canvas = mount();
  act(() => {
    canvas.dispatchEvent(new MouseEvent('mousedown', { bubbles: true }));
    window.dispatchEvent(new MouseEvent('mouseup'));
  });
  expect(sent.map((p) => p.action)).toEqual(['press', 'release']);
});

it('cancels the drag when the window loses focus, with no release', () => {
  const canvas = mount();
  act(() => {
    canvas.dispatchEvent(new MouseEvent('mousedown', { bubbles: true }));
    window.dispatchEvent(new Event('blur'));
    window.dispatchEvent(new MouseEvent('mouseup'));
  });
  expect(sent.map((p) => p.action)).toEqual(['press', 'cancel']);
});
//=============================================================================
