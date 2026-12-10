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
import { useFigureNavigation } from '../../src/panels/useFigureNavigation';
import type { FigureDisplayListResult } from '../../src/rpc/types';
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
});
//=============================================================================
afterEach(() => {
  dispose?.();
  vi.unstubAllGlobals();
});
//=============================================================================
// Mounts the hook on a 3-D figure; `indicator` sets RotateIndicator 'azimuthelevation'.
function mount(indicator: boolean, modeAllowed?: boolean) {
  const host = document.createElement('div');
  document.body.append(host);
  const root = createRoot(host);
  const viewLocally = vi.fn();
  const dl = {
    is3d: true,
    view: [-37.5, 30],
    rotatableAxes: [
      {
        handle: 22,
        rect: [0, 0, 1, 1],
        view: [-37.5, 30],
        rotateIndicator: indicator || undefined,
        modeAllowed,
      },
    ],
  } as unknown as FigureDisplayListResult;
  const state: { navigation?: ReturnType<typeof useFigureNavigation> } = {};
  function Stage() {
    state.navigation = useFigureNavigation({
      handle: 7,
      dl,
      displayListParams: () => ({}),
      apply: vi.fn(),
      viewLocally,
      axes: null,
      selectAxes: vi.fn(),
      action: vi.fn(async () => undefined),
      refreshProperties: vi.fn(async () => undefined),
    });
    return null;
  }
  act(() => root.render(<Stage />));
  dispose = () => {
    act(() => root.unmount());
    host.remove();
  };
  const rect = { left: 0, top: 0, width: 400, height: 300 };
  const drag = (dx: number, dy: number) => {
    act(() => state.navigation!.startRotateAt(rect, 100, 100));
    act(() => {
      window.dispatchEvent(new MouseEvent('mousemove', { clientX: 100 + dx, clientY: 100 + dy }));
    });
  };
  const release = () => act(() => window.dispatchEvent(new MouseEvent('mouseup')));
  return { state, drag, release, viewLocally };
}
//=============================================================================
it('turns half a degree of azimuth and a degree of elevation per pixel', () => {
  const { state, drag, release, viewLocally } = mount(false);
  drag(20, 10);
  expect(viewLocally).toHaveBeenLastCalledWith({ axesHandle: 22, azimuth: -47.5, elevation: 40 });
  expect(state.navigation!.rotationReadout).toBeNull();
  release();
});
//=============================================================================
it('shows the view while rotating an axes with RotateIndicator azimuthelevation', () => {
  const { state, drag, release } = mount(true);
  drag(20, 10);
  expect(state.navigation!.rotationReadout).toEqual({ azimuth: -47.5, elevation: 40 });
  release();
  expect(state.navigation!.rotationReadout).toBeNull();
});
//=============================================================================
//=============================================================================
it('does not turn an axes kept out of the rotation mode', () => {
  const { drag, release, viewLocally } = mount(false, false);
  drag(20, 10);
  release();
  expect(viewLocally).not.toHaveBeenCalled();
});
