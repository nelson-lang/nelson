//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// ax.Interactions on the page: the drag it chooses, the wheel zoom it keeps out,
// and the Dimensions of each gesture.
import type { MouseEvent as ReactMouseEvent } from 'react';
import { act } from 'react';
import { createRoot } from 'react-dom/client';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { axesZoomAllowed } from '../../src/panels/figureAxes';
import { gestureNavigation, keepZoomSpan } from '../../src/panels/figureLocalNavigation';
import { hitAxesRuler } from '../../src/panels/figureRulerPan';
import { useFigureNavigation } from '../../src/panels/useFigureNavigation';
import type { FigureDisplayListResult, RotatableAxes } from '../../src/rpc/types';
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
// Mounts the hook on a figure of one axes and drags across it without a mode.
function dragAcross(
  axis: Partial<RotatableAxes>,
  is3d = false,
  from: [number, number] = [100, 100],
  to: [number, number] = [200, 180]
) {
  const host = document.createElement('div');
  document.body.append(host);
  const root = createRoot(host);
  const viewLocally = vi.fn();
  const action = vi.fn(async (request: Record<string, unknown>) => {
    void request;
    return undefined;
  });
  const dl = {
    is3d,
    view: is3d ? [-37.5, 30] : [0, 90],
    rotatableAxes: [{ handle: 22, rect: [0, 0, 1, 1], view: [0, 90], is3d, ...axis }],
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
      action,
      refreshProperties: vi.fn(async () => undefined),
    });
    return null;
  }
  act(() => root.render(<Stage />));
  dispose = () => {
    act(() => root.unmount());
    host.remove();
  };
  const overlay = document.createElement('div');
  overlay.getBoundingClientRect = () => ({ left: 0, top: 0, width: 400, height: 300 } as DOMRect);
  host.append(overlay);
  const pick = vi.fn();
  act(() =>
    state.navigation!.beginModeless(
      {
        button: 0,
        clientX: from[0],
        clientY: from[1],
        currentTarget: overlay,
        preventDefault: () => undefined,
      } as unknown as ReactMouseEvent,
      pick
    )
  );
  act(() => {
    window.dispatchEvent(
      new MouseEvent('mousemove', {
        clientX: (from[0] + to[0]) / 2,
        clientY: (from[1] + to[1]) / 2,
      })
    );
  });
  // the gesture started by the first move follows the next ones
  act(() => {
    window.dispatchEvent(new MouseEvent('mousemove', { clientX: to[0], clientY: to[1] }));
  });
  const band = overlay.querySelector('.figure-panel__zoomband');
  act(() => {
    window.dispatchEvent(new MouseEvent('mouseup', { clientX: to[0], clientY: to[1] }));
  });
  return { band, viewLocally, action, pick };
}
//=============================================================================
it('zooms into a box drawn by a drag with a region zoom interaction', () => {
  const { band, action } = dragAcross({ drag: 'regionzoom' });
  expect(band).not.toBeNull();
  const zoom = action.mock.calls.map(([request]) => request).find((r) => r.action === 'zoom');
  expect(zoom).toMatchObject({ axesHandle: 22, regionXFrac: [0.25, 0.5] });
  // no callback of the zoom mode outside it
  expect(action.mock.calls.some(([request]) => request.action === 'modestart')).toBe(false);
});
//=============================================================================
it('keeps the box of a region zoom along its Dimensions', () => {
  const { band } = dragAcross({
    drag: 'regionzoom',
    navigation: { dimensions: 'xyz', regionDimensions: 'x' },
  });
  expect((band as HTMLElement).style.top).toBe('0%');
  expect((band as HTMLElement).style.height).toBe('100%');
});
//=============================================================================
it('rotates a 2-D axes whose interactions rotate it', () => {
  const { band, viewLocally } = dragAcross({ drag: 'rotate' });
  expect(band).toBeNull();
  expect(viewLocally).toHaveBeenCalled();
});
//=============================================================================
it('does nothing on a drag when no interaction drags', () => {
  const { band, viewLocally, action, pick } = dragAcross({ drag: 'none' });
  expect(band).toBeNull();
  expect(viewLocally).not.toHaveBeenCalled();
  expect(action).not.toHaveBeenCalled();
  expect(pick).not.toHaveBeenCalled();
});
//=============================================================================
it('keeps the wheel zoom out of an axes without a zoom interaction, but not in zoom mode', () => {
  const axis = { handle: 1, rect: [0, 0, 1, 1], view: [0, 90], wheelZoom: false } as RotatableAxes;
  expect(axesZoomAllowed(axis, false)).toBe(false);
  expect(axesZoomAllowed(axis, true)).toBe(true);
  expect(axesZoomAllowed({ ...axis, wheelZoom: undefined }, false)).toBe(true);
});
//=============================================================================
it('gives each gesture the dimensions of its interaction', () => {
  const navigation = { dimensions: 'xy', panDimensions: 'x', zoomDimensions: 'y' };
  expect(gestureNavigation(navigation, 'pan')?.dimensions).toBe('x');
  expect(gestureNavigation(navigation, 'zoom')?.dimensions).toBe('y');
  expect(gestureNavigation(navigation, 'region')?.dimensions).toBe('xy');
  expect(gestureNavigation(undefined, 'pan')).toBeUndefined();
});
//=============================================================================
it('finds the x or y ruler band of an axes beside its plot box', () => {
  const overlay = { left: 0, top: 0, width: 400, height: 300 };
  const axis = {
    handle: 3,
    rect: [0.1, 0.1, 0.8, 0.6],
    view: [0, 90],
    rulerPan: 'xy',
    rulers: { x: 'bottom', y: 'left' },
  } as RotatableAxes;
  // plot box from (40, 30) to (360, 210) px
  expect(hitAxesRuler([axis], overlay, 200, 225)).toEqual({ axis, dimension: 'x' });
  expect(hitAxesRuler([axis], overlay, 20, 100)).toEqual({ axis, dimension: 'y' });
  expect(hitAxesRuler([axis], overlay, 200, 20)).toBeNull();
  expect(hitAxesRuler([axis], overlay, 380, 100)).toBeNull();
  expect(hitAxesRuler([axis], overlay, 200, 260)).toBeNull();
  expect(hitAxesRuler([{ ...axis, rulerPan: 'y' }], overlay, 200, 225)).toBeNull();
  const opposite = { ...axis, rulers: { x: 'top', y: 'right' } } as RotatableAxes;
  expect(hitAxesRuler([opposite], overlay, 200, 20)?.dimension).toBe('x');
  expect(hitAxesRuler([opposite], overlay, 380, 100)?.dimension).toBe('y');
  expect(hitAxesRuler([{ ...axis, rulers: undefined }], overlay, 200, 225)).toBeNull();
});
//=============================================================================
it('pans the x dimension alone on a drag of the x ruler', async () => {
  const { action, pick } = dragAcross(
    { rect: [0.1, 0.1, 0.8, 0.6], rulerPan: 'xy', rulers: { x: 'bottom', y: 'left' } },
    false,
    [200, 225],
    [264, 280]
  );
  await new Promise((resolve) => setTimeout(resolve, 0));
  const pans = action.mock.calls.map(([request]) => request).filter((r) => r.action === 'pan');
  expect(pans.length).toBeGreaterThan(0);
  for (const request of pans) {
    expect(request.ruler).toBe('x');
    expect(request.dyFrac ?? 0).toBe(0);
  }
  expect(pans.reduce((sum, request) => sum + Number(request.dxFrac), 0)).toBeCloseTo(0.2, 6);
  expect(pick).not.toHaveBeenCalled();
});
//=============================================================================
it('keeps a zoom in from going under 99 eps of the largest limit', () => {
  expect(keepZoomSpan(0, 10)).toEqual([0, 10]);
  const [low, high] = keepZoomSpan(5 - 1e-15, 5 + 1e-15);
  expect(high - low).toBeGreaterThanOrEqual(99 * Number.EPSILON * 5 * 0.99);
  expect((low + high) / 2).toBeCloseTo(5, 12);
  // a span already larger is left as it is
  expect(keepZoomSpan(1e6, 1e6 + 1e-6)).toEqual([1e6, 1e6 + 1e-6]);
});
//=============================================================================
