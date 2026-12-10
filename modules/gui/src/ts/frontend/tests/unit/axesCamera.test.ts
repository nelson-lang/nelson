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
  carryModelToView,
  projectToPixels,
  solveAxesProjection,
} from '../../src/panels/axesCamera';
import type { FigureAxesCamera } from '../../src/rpc/types';
//=============================================================================
// Camera states and matrices produced by the engine: 14 scenes under 12 views each.
interface CameraCase {
  scene: string;
  view: [number, number];
  camera: FigureAxesCamera;
  gridModel?: number[];
  gridProjection?: number[];
}
const cases: CameraCase[] = JSON.parse(
  readFileSync(resolve(process.cwd(), 'tests/fixtures/axesCamera.json'), 'utf8')
);
//=============================================================================
// Largest pixel distance between the corners of the data box under two transforms.
function cornerError(
  expected: FigureAxesCamera,
  model: number[],
  projection: number[],
  viewport: number[]
): number {
  let worst = 0;
  const limits = expected.limits;
  for (let corner = 0; corner < 8; corner++) {
    const point: [number, number, number] = [
      limits[corner & 1 ? 1 : 0],
      limits[corner & 2 ? 3 : 2],
      limits[corner & 4 ? 5 : 4],
    ];
    const a = projectToPixels(expected.model, expected.projection, expected.viewport, ...point);
    const b = projectToPixels(model, projection, viewport, ...point);
    worst = Math.max(worst, Math.hypot(a[0] - b[0], a[1] - b[1]));
  }
  return worst;
}
//=============================================================================
describe('solveAxesProjection', () => {
  it('reproduces the engine transform of every painted view', () => {
    for (const entry of cases) {
      const solved = solveAxesProjection(entry.camera, entry.view[0], entry.view[1]);
      const error = cornerError(entry.camera, solved.model, solved.projection, solved.viewport);
      expect(error, `${entry.scene} ${entry.view}`).toBeLessThan(0.01);
      expect(solved.viewport, `${entry.scene} ${entry.view}`).toEqual(entry.camera.viewport);
      for (let k = 0; k < 16; k++) {
        const tolerance = 1e-9 * Math.max(1, Math.abs(entry.camera.model[k]));
        expect(Math.abs(solved.model[k] - entry.camera.model[k])).toBeLessThan(tolerance);
      }
    }
  });

  it('predicts another view from the state of a painted one, given its limits', () => {
    const scenes = new Map<string, CameraCase[]>();
    for (const entry of cases) {
      scenes.set(entry.scene, [...(scenes.get(entry.scene) ?? []), entry]);
    }
    for (const [scene, entries] of scenes) {
      // From the default 3-D view, then from the top view.
      for (const base of [entries[0], entries[3]]) {
        for (const entry of entries) {
          // A top view follows other limit and aspect rules: the engine frame takes over.
          if (entry.view[1] === 90) continue;
          // The layout of the axes comes with the frame: a camera aimed off the centre of the
          // box moves its decorations, and the axes then refit around them.
          const state = {
            ...base.camera,
            limits: entry.camera.limits,
            position: entry.camera.position,
            layoutPosition: entry.camera.layoutPosition,
          };
          const solved = solveAxesProjection(state, entry.view[0], entry.view[1]);
          const error = cornerError(entry.camera, solved.model, solved.projection, solved.viewport);
          expect(error, `${scene} ${base.view} -> ${entry.view}`).toBeLessThan(0.5);
        }
      }
    }
  });

  it('carries a surface model from the painted view to another one', () => {
    const scenes = new Map<string, CameraCase[]>();
    for (const entry of cases) {
      scenes.set(entry.scene, [...(scenes.get(entry.scene) ?? []), entry]);
    }
    for (const [scene, entries] of scenes) {
      const base = entries[0];
      if (!base.gridModel) continue;
      for (const entry of entries) {
        if (!entry.gridModel || !entry.gridProjection || entry.view[1] === 90) continue;
        const sameLimits =
          JSON.stringify(entry.camera.limits) === JSON.stringify(base.camera.limits);
        if (!sameLimits) continue;
        const solved = solveAxesProjection(base.camera, entry.view[0], entry.view[1]);
        const carried = carryModelToView(base.gridModel, base.camera.model, solved.model);
        expect(carried, scene).not.toBeNull();
        for (let k = 0; k < 16; k++) {
          const tolerance = 1e-6 * Math.max(1, Math.abs(entry.gridModel[k]));
          expect(
            Math.abs((carried as number[])[k] - entry.gridModel[k]),
            `${scene} ${entry.view} model[${k}]`
          ).toBeLessThan(tolerance);
          const depthTolerance = 1e-9 * Math.max(1, Math.abs(entry.gridProjection[k]));
          expect(
            Math.abs(solved.depthProjection[k] - entry.gridProjection[k]),
            `${scene} ${entry.view} projection[${k}]`
          ).toBeLessThan(depthTolerance);
        }
      }
    }
  });

  it('turns a top view by its azimuth unless its whole degrees are a quarter turn', () => {
    const base = cases.find((entry) => entry.view[1] !== 90) as CameraCase;
    const state = { ...base.camera, cameraUpVectorAuto: true, perspective: false };
    const limits = state.limits;
    const xSpan = limits[1] - limits[0];
    const ySpan = limits[3] - limits[2];
    expect(solveAxesProjection(state, 0, 90).renderedAs2D).toBe(true);
    const turned = solveAxesProjection(state, 30, 90);
    expect(turned.renderedAs2D).toBe(false);
    expect(turned.cameraUpVector[0]).toBeCloseTo(-0.5 * xSpan, 9);
    expect(turned.cameraUpVector[1]).toBeCloseTo((Math.sqrt(3) / 2) * ySpan, 9);
    const nearlyStraight = solveAxesProjection(state, 0.5, 90);
    expect(nearlyStraight.renderedAs2D).toBe(false);
    expect(nearlyStraight.cameraUpVector).toEqual([0, 1, 0]);
    expect(solveAxesProjection(state, 90.5, 90).cameraUpVector).toEqual([-1, 0, 0]);
    expect(solveAxesProjection(state, 180, 90).cameraUpVector).toEqual([0, -1, 0]);
    // an up vector set by hand keeps a top view in 3-D
    const manualUp = { ...state, cameraUpVectorAuto: false, cameraUpVector: [0, 1, 0] };
    expect(solveAxesProjection(manualUp, 0, 90).renderedAs2D).toBe(false);
  });

  it('frames a top view under a manual view angle from where its camera stands', () => {
    const base = cases.find(
      (entry) => entry.scene === 'default' && entry.view[0] === 0 && entry.view[1] === 90
    ) as CameraCase;
    const state = {
      ...base.camera,
      cameraViewAngleAuto: false,
      cameraViewAngle: 10,
      plotBoxAspectRatioAuto: false,
    };
    const solved = solveAxesProjection(state, 0, 90);
    expect(solved.renderedAs2D).toBe(true);
    const limits = state.limits;
    const dar = state.dataAspectRatio;
    const distance = (state.cameraPosition[2] - state.cameraTarget[2]) / dar[2];
    const seen = 2 * distance * Math.tan((10 * Math.PI) / 360);
    const bottom = projectToPixels(
      solved.model,
      solved.projection,
      solved.viewport,
      0,
      limits[2],
      0
    );
    const top = projectToPixels(solved.model, solved.projection, solved.viewport, 0, limits[3], 0);
    const boxHeight = (limits[3] - limits[2]) / dar[1];
    expect(Math.abs(top[1] - bottom[1])).toBeCloseTo((solved.viewport[3] * boxHeight) / seen, 1);
  });
});
//=============================================================================
