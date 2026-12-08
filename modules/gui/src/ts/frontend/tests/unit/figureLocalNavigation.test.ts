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
import { describe, expect, it } from 'vitest';
import {
  limitsRequests,
  navigationLimits,
  panAxesCamera,
  zoomAxesCamera,
} from '../../src/panels/figureLocalNavigation';
import { viewFigureLocally } from '../../src/panels/figureLocalView';
import type { DrawPrimitive, FigureDisplayListResult } from '../../src/rpc/types';
//=============================================================================
// Frames the engine painted before and after one pan or zoom request.
interface NavigationCase {
  scene: string;
  request: Record<string, number | string>;
  before: FigureDisplayListResult;
  after: FigureDisplayListResult;
}
const cases: NavigationCase[] = JSON.parse(
  readFileSync(resolve(process.cwd(), 'tests/fixtures/figureNavigation.json'), 'utf8')
);
const label = (entry: NavigationCase) => `${entry.scene} ${entry.request.action}`;
//=============================================================================
const floats = (blob: unknown): number[] => {
  if (blob instanceof Uint8Array)
    return Array.from(new Float32Array(blob.buffer, blob.byteOffset, blob.byteLength / 4));
  const text = atob(blob as string);
  const bytes = Uint8Array.from(text, (c) => c.charCodeAt(0));
  return Array.from(new Float32Array(bytes.buffer));
};
const markerPositions = (primitive: DrawPrimitive): number[] => {
  const values = floats((primitive as { data: unknown }).data);
  const out: number[] = [];
  for (let i = 0; i + 2 < values.length; i += 5) out.push(values[i], values[i + 1]);
  return out;
};
const children = (frame: FigureDisplayListResult, kind: string) =>
  frame.primitives.filter((primitive) => primitive.part === 11 && primitive.kind === kind);
// The step the page computes for the request of a case.
const stepOf = (entry: NavigationCase) => {
  const camera = entry.before.axesCameras![0];
  const request = entry.request as Record<string, number>;
  return entry.request.action === 'pan'
    ? panAxesCamera(camera, request.dxFrac, request.dyFrac)
    : zoomAxesCamera(camera, request.factor, request.focusXFrac, request.focusYFrac);
};
const shownOf = (entry: NavigationCase) => {
  const camera = entry.before.axesCameras![0];
  return viewFigureLocally(entry.before, {
    axesHandle: camera.handle,
    azimuth: camera.view[0],
    elevation: camera.view[1],
    camera: stepOf(entry)!,
  }) as FigureDisplayListResult;
};
//=============================================================================
describe('pan and zoom steps computed on the page', () => {
  it.each(cases.map((entry) => [label(entry), entry] as const))(
    'reach the limits and camera of the engine for %s',
    (_name, entry) => {
      const step = stepOf(entry);
      const after = entry.after.axesCameras![0];
      expect(step).not.toBeNull();
      if (step!.limits) {
        step!.limits.forEach((value, k) => expect(value).toBeCloseTo(after.limits[k], 9));
      }
      step!.cameraPosition?.forEach((value, k) =>
        expect(value).toBeCloseTo(after.cameraPosition[k], 9)
      );
      step!.cameraTarget?.forEach((value, k) =>
        expect(value).toBeCloseTo(after.cameraTarget[k], 9)
      );
      if (step!.cameraViewAngle !== undefined)
        expect(step!.cameraViewAngle).toBeCloseTo(after.cameraViewAngle, 9);
    }
  );
});
//=============================================================================
// Page box of the axes of a frame, from its camera.
const boxOf = (frame: FigureDisplayListResult) => {
  const camera = frame.axesCameras![0];
  const [x, y, w, h] = camera.position;
  const top = camera.frame[1] - y - h + (camera.offset[2] ?? 0);
  return { left: x + camera.offset[0], top, right: x + camera.offset[0] + w, bottom: top + h };
};
// Every point the engine drew well inside the box has a point of the page on it: the
// engine leaves out or cuts what falls outside.
const expectCovered = (shown: number[], engine: number[], frame: FigureDisplayListResult) => {
  const box = boxOf(frame);
  let checked = 0;
  for (let i = 0; i + 1 < engine.length; i += 2) {
    const [x, y] = [engine[i], engine[i + 1]];
    if (x < box.left + 2 || x > box.right - 2 || y < box.top + 2 || y > box.bottom - 2) continue;
    let nearest = Infinity;
    for (let k = 0; k + 1 < shown.length; k += 2) {
      nearest = Math.min(nearest, Math.hypot(shown[k] - x, shown[k + 1] - y));
    }
    expect(nearest).toBeLessThan(0.75);
    checked++;
  }
  expect(checked).toBeGreaterThan(0);
};
//=============================================================================
describe('a 2-D frame under new limits', () => {
  const flat = cases.filter((entry) => entry.before.axesCameras![0].flat);
  it.each(flat.map((entry) => [label(entry), entry] as const))(
    'moves the data of %s where the engine draws it',
    (_name, entry) => {
      const shown = shownOf(entry);
      for (const kind of ['polyline', 'points']) {
        const of = (frame: FigureDisplayListResult) =>
          children(frame, kind).flatMap((primitive) =>
            kind === 'points'
              ? markerPositions(primitive)
              : floats((primitive as { pointsB64: unknown }).pointsB64)
          );
        if (of(entry.after).length) expectCovered(of(shown), of(entry.after), entry.after);
      }
      // An image keeps the edges the engine shows inside the box.
      const image = children(shown, 'image')[0] as Extract<DrawPrimitive, { kind: 'image' }>;
      const engine = children(entry.after, 'image')[0] as typeof image;
      if (engine) {
        const box = boxOf(entry.after);
        const inside = (value: number, low: number, high: number) =>
          value > low + 2 && value < high - 2;
        if (inside(engine.x, box.left, box.right)) expect(image.x).toBeCloseTo(engine.x, 3);
        if (inside(engine.x + engine.w, box.left, box.right))
          expect(image.x + image.w).toBeCloseTo(engine.x + engine.w, 3);
        if (inside(engine.y, box.top, box.bottom)) expect(image.y).toBeCloseTo(engine.y, 3);
        if (inside(engine.y + engine.h, box.top, box.bottom))
          expect(image.y + image.h).toBeCloseTo(engine.y + engine.h, 3);
      }
      // The box stays and the camera of the frame shown has the new limits.
      const lines = (frame: FigureDisplayListResult) =>
        frame.primitives.filter((primitive) => primitive.part === 3);
      expect(lines(shown)).toEqual(lines(entry.before));
      expect(shown.axesCameras![0].limits.slice(0, 4)).toEqual(stepOf(entry)!.limits!.slice(0, 4));
    }
  );

  it('keeps the grid lines inside the box, across its whole height or width', () => {
    const entry = flat.find((item) => item.scene === 'plot' && item.request.action === 'pan')!;
    const shown = shownOf(entry);
    const at = shown.primitives.findIndex((primitive) => primitive.part === 2);
    expect(shown.primitives[at - 1].kind).toBe('clip');
    expect(shown.primitives[at - 2].kind).toBe('clipSave');
    const grid = (frame: FigureDisplayListResult) =>
      floats((frame.primitives.find((p) => p.part === 2) as { pointsB64: unknown }).pointsB64);
    const before = grid(entry.before);
    const moved = grid(shown);
    for (let i = 0; i + 3 < before.length; i += 4) {
      if (Math.abs(before[i] - before[i + 2]) < 0.5) {
        // A vertical line keeps its ends on the box and moves sideways.
        expect(moved[i + 1]).toBe(before[i + 1]);
        expect(moved[i + 3]).toBe(before[i + 3]);
        expect(moved[i]).not.toBe(before[i]);
      } else {
        expect(moved[i]).toBe(before[i]);
        expect(moved[i + 2]).toBe(before[i + 2]);
      }
    }
  });
});
//=============================================================================
describe('a 3-D frame under a new camera', () => {
  const deep = cases.filter((entry) => !entry.before.axesCameras![0].flat);
  it.each(deep.map((entry) => [label(entry), entry] as const))(
    'carries the scene of %s to where the engine draws it',
    (_name, entry) => {
      const shown = shownOf(entry);
      // A surface keeps its vertices: only its transform changes. A line mesh is cut
      // to the new limits by the engine, so only its projection can be compared.
      (entry.after.surfaceGrids ?? []).forEach((wanted, index) => {
        const moved = shown.surfaceGrids![index];
        for (let k = 0; k < 16; k++) {
          expect(Math.abs(moved.model[k] - wanted.model[k])).toBeLessThan(1e-6);
          expect(Math.abs(moved.projection[k] - wanted.projection[k])).toBeLessThan(1e-6);
        }
        expect(moved.viewport).toEqual(wanted.viewport);
      });
      (entry.after.webglMeshes ?? []).forEach((wanted, index) => {
        const moved = shown.webglMeshes![index];
        for (let k = 0; k < 16; k++) {
          expect(Math.abs(moved.projection[k] - wanted.projection[k])).toBeLessThan(1e-6);
        }
      });
      const markers = (frame: FigureDisplayListResult) =>
        children(frame, 'points').flatMap(markerPositions);
      if (markers(entry.after).length)
        expectCovered(markers(shown), markers(entry.after), entry.after);
    }
  );
});
//=============================================================================
describe('limitsRequests', () => {
  const reverse = [false, false, false];
  it('asks one zoom about the focus that reaches the limits shown', () => {
    const from = [0, 10, 0, 4];
    // Two zooms about nearby points.
    const once = [2 + (0 - 2) / 1.2, 2 + (10 - 2) / 1.2, 1 + (0 - 1) / 1.2, 1 + (4 - 1) / 1.2];
    const twice = [
      2.5 + (once[0] - 2.5) / 1.1,
      2.5 + (once[1] - 2.5) / 1.1,
      1.2 + (once[2] - 1.2) / 1.1,
      1.2 + (once[3] - 1.2) / 1.1,
    ];
    const requests = limitsRequests(from, twice, reverse);
    expect(requests).toHaveLength(1);
    expect(requests[0].action).toBe('zoom');
    expect(requests[0].factor as number).toBeCloseTo(1.32, 12);
    const zoomed = zoomAxesCamera(
      { limits: [...from, -1, 1], view: [0, 90], reverse } as never,
      requests[0].factor as number,
      requests[0].focusXFrac as number,
      requests[0].focusYFrac as number
    )!.limits!;
    zoomed.slice(0, 4).forEach((value, k) => expect(value).toBeCloseTo(twice[k], 9));
  });

  it('asks a pan for a shift and a centred zoom with a pan past the box', () => {
    const shifted = limitsRequests([0, 10, 0, 4], [1, 11, -1, 3], [true, false, false]);
    expect(shifted).toEqual([{ action: 'pan', dxFrac: 0.1, dyFrac: -0.25 }]);
    const far = limitsRequests([0, 10, 0, 4], [20, 25, 0, 2], reverse);
    expect(far.map((request) => request.action)).toEqual(['zoom', 'pan']);
    expect(far[0]).toEqual({ action: 'zoom', factor: 2 });
  });
});
//=============================================================================
//=============================================================================
describe('navigationLimits', () => {
  const before = [0, 10, 0, 10];
  it('keeps the limits computed without InteractionOptions', () => {
    expect(navigationLimits(before, [2, 8, 2, 8], undefined, undefined)).toEqual([2, 8, 2, 8]);
  });
  it('keeps a dimension left out of LimitsDimensions', () => {
    const navigation = { dimensions: 'x' };
    expect(navigationLimits(before, [2, 8, 2, 8], navigation, undefined)).toEqual([2, 8, 0, 10]);
  });
  it('slides a bounded view back inside the outer limits', () => {
    const navigation = { dimensions: 'xy', panBounds: [-2, 12, null, null] };
    expect(navigationLimits(before, [5, 15, 5, 15], navigation, navigation.panBounds)).toEqual([
      2, 12, 5, 15,
    ]);
    expect(navigationLimits(before, [-6, 4, 0, 10], navigation, navigation.panBounds)).toEqual([
      -2, 8, 0, 10,
    ]);
  });
  it('gives the outer limits to a view as wide or wider', () => {
    const navigation = { dimensions: 'xy', zoomBounds: [-2, 12, 0, 20] };
    expect(navigationLimits(before, [-5, 15, -5, 15], navigation, navigation.zoomBounds)).toEqual([
      -2, 12, 0, 20,
    ]);
  });
  it('pans and zooms a 2-D camera inside the bounds', () => {
    const camera = {
      handle: 1,
      view: [0, 90],
      limits: [0, 10, 0, 10, -1, 1],
      reverse: [false, false, false],
    } as unknown as Parameters<typeof panAxesCamera>[0];
    const navigation = {
      dimensions: 'xy',
      panBounds: [-2, 12, null, null],
      zoomBounds: [-2, 12, null, null],
    };
    expect(panAxesCamera(camera, -0.5, 0, navigation)?.limits?.slice(0, 2)).toEqual([2, 12]);
    expect(
      zoomAxesCamera(camera, 0.5, undefined, undefined, navigation)?.limits?.slice(0, 4)
    ).toEqual([-2, 12, -5, 15]);
  });
  it('keeps the limits of a dimension left out of a 3-D pan or zoom', () => {
    const camera = cases.find((entry) => entry.scene === 'surf' && entry.request.action === 'pan')!
      .before.axesCameras![0];
    const free = panAxesCamera(camera, 0.1, -0.05)!;
    const panned = panAxesCamera(camera, 0.1, -0.05, { dimensions: 'x' })!;
    expect(panned.limits![0]).toBeCloseTo(free.limits![0], 12);
    expect(panned.limits!.slice(2)).toEqual(camera.limits.slice(2));
    expect(panned.cameraTarget![1]).toBe(camera.cameraTarget[1]);
    const zoomed = zoomAxesCamera(camera, 2, undefined, undefined, { dimensions: 'xy' })!;
    expect(zoomed.cameraViewAngle).toBeUndefined();
    const [x0, x1] = camera.limits;
    expect(zoomed.limits!.slice(0, 2)).toEqual([x0 + (x1 - x0) / 4, x1 - (x1 - x0) / 4]);
    expect(zoomed.limits!.slice(4)).toEqual(camera.limits.slice(4));
    // With every dimension free, the zoom narrows all the limits and keeps the view angle.
    const full = zoomAxesCamera(camera, 2)!;
    expect(full.cameraViewAngle).toBeUndefined();
    const [z0, z1] = camera.limits.slice(4);
    expect(full.limits![4]).toBeCloseTo(z0 + (z1 - z0) / 4, 12);
    expect(full.limits![5]).toBeCloseTo(z1 - (z1 - z0) / 4, 12);
  });

  it('zooms a logarithmic 3-D axes about the centre of its limits, as the engine does', () => {
    const camera = cases.find((entry) => entry.scene === 'surf' && entry.request.action === 'pan')!
      .before.axesCameras![0];
    const centred = zoomAxesCamera(camera, 2)!.limits!;
    const linear = zoomAxesCamera(camera, 2, 0.2, 0.3)!.limits!;
    expect(linear).not.toEqual(centred);
    const logarithmic = { ...camera, logScale: [false, false, true] };
    expect(zoomAxesCamera(logarithmic, 2, 0.2, 0.3)!.limits).toEqual(centred);
  });
});
