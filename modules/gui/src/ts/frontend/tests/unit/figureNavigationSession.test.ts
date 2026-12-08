//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { isEngineBusy } from '../../src/desktop/engineSession';
import { panAxesCamera, zoomAxesCamera } from '../../src/panels/figureLocalNavigation';
import { viewFigureLocally, type FigureLocalView } from '../../src/panels/figureLocalView';
import {
  createFigureNavigationSession,
  FOLLOW_INTERVAL_MS,
  type FigureLocalHost,
} from '../../src/panels/figureNavigationSession';
import type { FigureDisplayListResult } from '../../src/rpc/types';
//=============================================================================
vi.mock('../../src/desktop/engineSession', () => ({ isEngineBusy: vi.fn(() => false) }));
interface NavigationCase {
  scene: string;
  request: Record<string, number | string>;
  before: FigureDisplayListResult;
  after: FigureDisplayListResult;
}
const cases: NavigationCase[] = JSON.parse(
  readFileSync(resolve(process.cwd(), 'tests/fixtures/figureNavigation.json'), 'utf8')
);
const find = (scene: string, action: string) =>
  cases.find((entry) => entry.scene === scene && entry.request.action === action)!;
//=============================================================================
beforeEach(() => {
  vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'performance'] });
  vi.mocked(isEngineBusy).mockReturnValue(false);
});
afterEach(() => vi.useRealTimers());
//=============================================================================
function setup(frame: FigureDisplayListResult) {
  let painted = frame;
  let view: FigureLocalView | null = null;
  const shows: (FigureLocalView | null)[] = [];
  const host: FigureLocalHost = {
    painted: () => painted,
    view: () => view,
    show: (next) => {
      view = next;
      shows.push(next);
    },
  };
  const completions: (() => void)[] = [];
  const action = vi.fn(
    (_request: Record<string, unknown>) => new Promise<void>((done) => completions.push(done))
  );
  const camera = frame.axesCameras![0];
  const session = createFigureNavigationSession({ host, axesHandle: camera.handle, action });
  // The engine answers the oldest request, its frame painted first.
  const answer = async (next?: FigureDisplayListResult) => {
    if (next) painted = next;
    completions.shift()!();
    await Promise.resolve();
    await Promise.resolve();
  };
  return { session, action, shows, camera, view: () => view, answer, host };
}
const floats = (blob: unknown): number[] => {
  const text = atob(blob as string);
  return Array.from(new Float32Array(Uint8Array.from(text, (c) => c.charCodeAt(0)).buffer));
};
const blobFloats = (blob: unknown): number[] =>
  blob instanceof Uint8Array
    ? Array.from(new Float32Array(blob.buffer, blob.byteOffset, blob.byteLength / 4))
    : floats(blob);
const curve = (frame: FigureDisplayListResult) =>
  blobFloats(
    (frame.primitives.find((p) => p.part === 11 && p.kind === 'polyline') as { pointsB64: unknown })
      .pointsB64
  );
//=============================================================================
it('shows each pan step at once and asks the engine once it is free, merged', () => {
  vi.mocked(isEngineBusy).mockReturnValue(true);
  const { session, action, view, camera } = setup(find('plot', 'pan').before);
  session.pan(10, 0, 500, 400);
  session.pan(15, -8, 500, 400);
  expect(action).not.toHaveBeenCalled();
  const once = panAxesCamera(camera, 10 / 500, 0)!;
  const twice = panAxesCamera({ ...camera, limits: once.limits! }, 15 / 500, -8 / 400)!;
  expect(view()?.camera?.limits).toEqual(twice.limits);
  vi.advanceTimersByTime(5 * FOLLOW_INTERVAL_MS);
  expect(action).not.toHaveBeenCalled();
  vi.mocked(isEngineBusy).mockReturnValue(false);
  vi.advanceTimersByTime(FOLLOW_INTERVAL_MS);
  expect(action).toHaveBeenCalledOnce();
  expect(action.mock.calls[0][0]).toEqual({
    action: 'pan',
    axesHandle: camera.handle,
    dxFrac: 25 / 500,
    dyFrac: -8 / 400,
    compactView: true,
  });
});
//=============================================================================
it('keeps the gesture in place over a frame the engine paints meanwhile', async () => {
  const entry = find('plot', 'pan');
  const { session, action, view, answer, shows } = setup(entry.before);
  // The fixture request: a tenth of the box to the right, a twentieth up.
  session.pan(50, -25, 500, 500);
  expect(action).toHaveBeenCalledOnce();
  session.pan(50, 0, 500, 500);
  const held = view()!;
  const fromBefore = viewFigureLocally(entry.before, held)!;
  const fromAfter = viewFigureLocally(entry.after, held)!;
  // Same picture from either frame: the points the engine kept land on the page curve.
  const shown = curve(fromBefore);
  const rebased = curve(fromAfter);
  const box = entry.after.axesCameras![0].position;
  let compared = 0;
  for (let i = 0; i + 1 < rebased.length; i += 2) {
    if (rebased[i] < box[0] + 2 || rebased[i] > box[0] + box[2] - 2) continue;
    const nearest = Math.min(
      ...shown
        .filter((_, k) => k % 2 === 0)
        .map((x, k) => Math.hypot(x - rebased[i], shown[2 * k + 1] - rebased[i + 1]))
    );
    expect(nearest).toBeLessThan(0.75);
    compared++;
  }
  expect(compared).toBeGreaterThan(2);
  // The first answer brings the engine frame: the view stays, the rest follows.
  await answer(entry.after);
  expect(view()).toBe(held);
  vi.advanceTimersByTime(FOLLOW_INTERVAL_MS);
  expect(action).toHaveBeenCalledTimes(2);
  expect(action.mock.calls[1][0]).toMatchObject({ action: 'pan', dxFrac: 0.1, dyFrac: 0 });
  // Once the engine has everything, its frame replaces the page view.
  await answer();
  expect(view()).toBeNull();
  expect(shows[shows.length - 1]).toBeNull();
});
//=============================================================================
it('narrows the limits of a 3-D axes and merges the zoom factors', async () => {
  const { session, action, view, camera, answer } = setup(find('surf', 'zoom').before);
  session.zoom(1.2);
  session.zoom(1.2);
  session.zoom(1.25);
  // Zooms about the centre of the limits compose: 1.2, then 1.2 * 1.25.
  const reached = zoomAxesCamera(camera, 1.2 * 1.5)!.limits!;
  view()!.camera!.limits!.forEach((value, k) => expect(value).toBeCloseTo(reached[k], 10));
  expect(view()!.camera!.cameraViewAngle).toBeUndefined();
  expect(action).toHaveBeenCalledOnce();
  await answer();
  vi.advanceTimersByTime(FOLLOW_INTERVAL_MS);
  expect(action).toHaveBeenCalledTimes(2);
  expect(action.mock.calls[1][0].factor as number).toBeCloseTo(1.5, 12);
  expect(action.mock.calls[1][0]).not.toHaveProperty('focusXFrac');
});
//=============================================================================
it('asks a 2-D axes for the limits shown after zooms about moving points', async () => {
  const { session, action, view, camera, answer } = setup(find('plot', 'zoom').before);
  session.zoom(1.2, 0.3, 0.4);
  const reached = zoomAxesCamera(camera, 1.2, 0.3, 0.4)!.limits!;
  session.zoom(1.1, 0.32, 0.45);
  session.zoom(1.1, 0.35, 0.5);
  const target = view()!.camera!.limits!;
  await answer();
  vi.advanceTimersByTime(FOLLOW_INTERVAL_MS);
  // Applying what the engine is asked, as it applies it, gives the limits shown.
  let limits = reached;
  for (const [request] of action.mock.calls.slice(1)) {
    const at = { ...camera, limits };
    const step =
      request.action === 'zoom'
        ? zoomAxesCamera(
            at,
            request.factor as number,
            request.focusXFrac as number | undefined,
            request.focusYFrac as number | undefined
          )
        : panAxesCamera(at, request.dxFrac as number, request.dyFrac as number);
    limits = step!.limits!;
  }
  expect(action.mock.calls.length).toBeGreaterThan(1);
  limits.slice(0, 4).forEach((value, k) => expect(value).toBeCloseTo(target[k], 9));
});
//=============================================================================
it('hands the engine what a gesture holds when another one starts', () => {
  const frame = find('plot', 'pan').before;
  const first = setup(frame);
  first.session.pan(10, 0, 500, 400);
  first.session.pan(10, 0, 500, 400);
  expect(first.action).toHaveBeenCalledOnce();
  const other = createFigureNavigationSession({
    host: first.host,
    axesHandle: first.camera.handle,
    action: first.action,
  });
  other.zoom(1.5, 0.5, 0.5);
  expect(first.action.mock.calls.map(([request]) => request.action)).toEqual([
    'pan',
    'pan',
    'zoom',
  ]);
  expect(first.action.mock.calls[1][0]).toMatchObject({ action: 'pan', dxFrac: 10 / 500 });
});
//=============================================================================
