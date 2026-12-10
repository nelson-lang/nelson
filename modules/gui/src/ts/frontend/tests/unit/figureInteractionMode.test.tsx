//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { MouseEvent as ReactMouseEvent } from 'react';
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { figureToolOfMode, useFigureNavigation } from '../../src/panels/useFigureNavigation';
import { rpc } from '../../src/rpc/client';
import type { FigureDisplayListResult, FigureInteractionMode } from '../../src/rpc/types';
//=============================================================================
vi.mock('../../src/rpc/client', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../../src/rpc/client')>()),
  rpc: vi.fn(async () => null),
}));
let dispose: () => void;
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
    callback(0);
    return 1;
  });
  vi.stubGlobal('cancelAnimationFrame', () => undefined);
  vi.mocked(rpc).mockClear();
});
//=============================================================================
afterEach(() => {
  dispose?.();
  vi.unstubAllGlobals();
});
//=============================================================================
const mode = (name: FigureInteractionMode['mode'], revision: number): FigureInteractionMode => ({
  mode: name,
  direction: 'in',
  zoomMotion: 'both',
  panMotion: 'both',
  revision,
});
// A 2D axes on the left and a 3D one on the right of one figure.
function displayList(interactionMode?: FigureInteractionMode) {
  return {
    is3d: true,
    view: [0, 90],
    rotatableAxes: [
      { handle: 21, rect: [0, 0, 0.5, 1], view: [0, 90], is3d: false },
      { handle: 22, rect: [0.5, 0, 0.5, 1], view: [-37.5, 30], is3d: true },
    ],
    interactionMode,
  } as unknown as FigureDisplayListResult;
}
// Mounts the navigation of a figure; render() shows it a new display list.
function mount(action: (request: Record<string, unknown>) => Promise<void>) {
  const host = document.createElement('div');
  document.body.append(host);
  const root: Root = createRoot(host);
  const state: { navigation?: ReturnType<typeof useFigureNavigation> } = {};
  function Stage({ dl }: { dl: FigureDisplayListResult }) {
    state.navigation = useFigureNavigation({
      handle: 7,
      dl,
      displayListParams: () => ({}),
      apply: vi.fn(),
      viewLocally: vi.fn(),
      axes: null,
      selectAxes: vi.fn(),
      action,
      refreshProperties: vi.fn(async () => undefined),
    });
    return null;
  }
  const render = (dl: FigureDisplayListResult) => act(() => root.render(<Stage dl={dl} />));
  dispose = () => {
    act(() => root.unmount());
    host.remove();
  };
  return { state, render };
}
//=============================================================================
it('maps the modes of the figure to the tools of the page', () => {
  expect(figureToolOfMode('zoom')).toBe('zoom');
  expect(figureToolOfMode('pan')).toBe('pan');
  expect(figureToolOfMode('rotate')).toBe('rotate');
  expect(figureToolOfMode('brush')).toBe('brush');
  expect(figureToolOfMode('datacursor')).toBe('inspect');
  expect(figureToolOfMode('none')).toBe('inspect');
});
//=============================================================================
it('follows a mode set from the command line', () => {
  const { state, render } = mount(vi.fn(async () => undefined));
  render(displayList(mode('pan', 3)));
  expect(state.navigation!.tool).toBe('pan');
  render(displayList(mode('none', 4)));
  expect(state.navigation!.tool).toBe('inspect');
  render(displayList(mode('rotate', 5)));
  expect(state.navigation!.tool).toBe('rotate');
});
//=============================================================================
it('sends a tool picked on the page to the engine as the mode of the figure', () => {
  const action = vi.fn(async (_request: Record<string, unknown>) => undefined);
  const { state, render } = mount(action);
  render(displayList(mode('none', 0)));
  act(() => state.navigation!.setTool('zoom'));
  expect(state.navigation!.tool).toBe('zoom');
  expect(action).toHaveBeenCalledWith({ action: 'mode', mode: 'zoom' });
});
//=============================================================================
it('ignores a frame drawn before the engine took the picked tool', async () => {
  let resolve: () => void = () => undefined;
  const action = vi.fn(() => new Promise<void>((done) => (resolve = done)));
  const { state, render } = mount(action);
  render(displayList(mode('none', 0)));
  act(() => state.navigation!.setTool('pan'));
  // a frame of the old mode, still on its way
  render(displayList(mode('zoom', 1)));
  expect(state.navigation!.tool).toBe('pan');
  await act(async () => resolve());
  render(displayList(mode('pan', 2)));
  expect(state.navigation!.tool).toBe('pan');
  // a later command line change is taken up again
  render(displayList(mode('rotate', 3)));
  expect(state.navigation!.tool).toBe('rotate');
});
//=============================================================================
it('pans a 2D axes of a figure that also holds a 3D one instead of rotating it', () => {
  const action = vi.fn(async (_request: Record<string, unknown>) => undefined);
  const { state, render } = mount(action);
  render(displayList());
  const target = { getBoundingClientRect: () => ({ left: 0, top: 0, width: 800, height: 400 }) };
  const press = {
    button: 0,
    clientX: 200,
    clientY: 200,
    currentTarget: target,
  } as unknown as ReactMouseEvent;
  act(() => state.navigation!.beginModeless(press, vi.fn()));
  act(() => {
    window.dispatchEvent(new MouseEvent('mousemove', { clientX: 240, clientY: 200 }));
  });
  act(() => {
    window.dispatchEvent(new MouseEvent('mouseup', { clientX: 240, clientY: 200 }));
  });
  expect(rpc).not.toHaveBeenCalledWith('figure.setView', expect.anything());
  expect(action.mock.calls.some(([request]) => request.action === 'pan')).toBe(true);
});
//=============================================================================
