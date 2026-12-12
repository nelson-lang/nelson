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
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { FigureInspector } from '../../src/panels/FigureInspector';
import { mockFigureAction } from '../../src/rpc/mockFigureActions';
import type { FigureAxesState, FigureInspectorState } from '../../src/rpc/figureTypes';
//=============================================================================
let host: HTMLDivElement, root: Root;
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  localStorage.clear();
  host = document.createElement('div');
  document.body.append(host);
  root = createRoot(host);
});
//=============================================================================
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
  localStorage.clear();
});
//=============================================================================
function renderInspector(action: (request: Record<string, unknown>) => Promise<unknown>) {
  const state = mockFigureAction(
    { handle: 0, title: '', kind: 'line' },
    { action: 'state' },
    { handle: 0, width: 400, height: 300, primitives: [] }
  ).state as FigureInspectorState;
  const axes = { ...state.axes[0], View: [-37.5, 30] } as FigureAxesState;
  act(() =>
    root.render(
      <FigureInspector
        state={state}
        axes={axes}
        model={null}
        tree={null}
        selectedObject={0}
        selectObject={vi.fn()}
        action={action}
      />
    )
  );
  return host.querySelector<HTMLInputElement>('input[type=range][aria-label="Azimuth"]')!;
}
//=============================================================================
function drag(input: HTMLInputElement, value: number) {
  act(() => {
    Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(
      input,
      String(value)
    );
    input.dispatchEvent(new Event('input', { bubbles: true }));
  });
}
//=============================================================================
it('turns the view while the azimuth thumb is dragged, one request at a time', async () => {
  const answers: Array<() => void> = [];
  const action = vi.fn(
    () =>
      new Promise<unknown>((resolve) => {
        answers.push(() => resolve({}));
      })
  );
  const input = renderInspector(action);
  act(() => input.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true })));
  drag(input, 10);
  expect(action).toHaveBeenCalledTimes(1);
  expect(action.mock.calls[0][0]).toMatchObject({ action: 'view', azimuth: 10, elevation: 30 });
  // the engine is busy: the steps in between give way to the latest one
  drag(input, 20);
  drag(input, 30);
  expect(action).toHaveBeenCalledTimes(1);
  await act(async () => answers.shift()!());
  expect(action).toHaveBeenCalledTimes(2);
  expect(action.mock.calls[1][0]).toMatchObject({ azimuth: 30 });
  await act(async () => answers.shift()!());
  // the release sends nothing more when the last value already went
  act(() => input.dispatchEvent(new PointerEvent('pointerup', { bubbles: true })));
  expect(action).toHaveBeenCalledTimes(2);
  // the whole drag is one undo step
  const groups = action.mock.calls.map(
    (call) => (call[0] as { historyGroup: string }).historyGroup
  );
  expect(groups[0]).toBeTruthy();
  expect(groups[1]).toBe(groups[0]);
});
//=============================================================================
it('starts a new undo step for the next drag', async () => {
  const action = vi.fn(() => Promise.resolve({}));
  const input = renderInspector(action);
  drag(input, 15);
  await act(async () => undefined);
  act(() => input.dispatchEvent(new PointerEvent('pointerup', { bubbles: true })));
  drag(input, 45);
  await act(async () => undefined);
  act(() => input.dispatchEvent(new PointerEvent('pointerup', { bubbles: true })));
  const groups = action.mock.calls.map(
    (call) => (call[0] as { historyGroup: string }).historyGroup
  );
  expect(groups.length).toBe(2);
  expect(groups[1]).not.toBe(groups[0]);
});
//=============================================================================
