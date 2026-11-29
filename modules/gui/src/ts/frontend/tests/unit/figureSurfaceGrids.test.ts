//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it } from 'vitest';
import type { FigureSurfaceGrid } from '../../src/rpc/types';
import {
  hasCompleteFigureSurfaceGrids,
  retainFigureSurfaceGrids,
  type FigureSurfaceResources,
} from '../../src/panels/figureSurfaceGrids';
import { prepareGridLighting } from '../../src/panels/figureSurfaceGridRenderer';
//=============================================================================
const identity = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
function grid(overrides: Partial<FigureSurfaceGrid> = {}): FigureSurfaceGrid {
  const channel = (revision: string, values?: Float32Array) => ({
    revision,
    width: 2,
    height: 2,
    offset: 0,
    values,
  });
  return {
    id: 7,
    rows: 2,
    cols: 2,
    model: identity,
    projection: identity,
    viewport: [0, 0, 10, 10],
    origin: [0, 0, 0],
    faceMode: 'flat',
    edgeMode: 'color',
    faceColor: [1, 1, 1, 1],
    edgeColor: [0, 0, 0, 1],
    meshStyle: 'both',
    lineWidth: 1,
    faceLighting: 'none',
    edgeLighting: 'none',
    x: channel('1', new Float32Array([0, 1, 0, 1])),
    y: channel('2', new Float32Array([0, 0, 1, 1])),
    z: channel('3', new Float32Array([0, 1, 2, 3])),
    color: 'z',
    colormap: { revision: '9', count: 1, values: new Uint8Array([1, 2, 3, 255]) },
    ...overrides,
  };
}
//=============================================================================
describe('surface grid arrays', () => {
  it('keeps the arrays a later frame does not carry', () => {
    const resources: FigureSurfaceResources = new Map();
    const first = retainFigureSurfaceGrids([grid()], resources);
    expect(hasCompleteFigureSurfaceGrids(first)).toBe(true);
    // Only Z changed: the frame names the other arrays by revision, without their bytes.
    const next = grid({
      x: { revision: '1', width: 2, height: 2, offset: 0 },
      y: { revision: '2', width: 2, height: 2, offset: 0 },
      z: { revision: '4', width: 2, height: 2, offset: 0, values: new Float32Array([5, 6, 7, 8]) },
      colormap: { revision: '9', count: 1 },
    });
    const second = retainFigureSurfaceGrids([next], resources);
    expect(hasCompleteFigureSurfaceGrids(second)).toBe(true);
    expect(Array.from(second[0].x.values!)).toEqual([0, 1, 0, 1]);
    expect(Array.from(second[0].z.values!)).toEqual([5, 6, 7, 8]);
    expect(Array.from(second[0].colormap!.values!)).toEqual([1, 2, 3, 255]);
    // The superseded Z array is dropped from the store.
    expect(resources.has('7:z:3')).toBe(false);
  });
  it('reports a grid whose array was never received', () => {
    const resources: FigureSurfaceResources = new Map();
    const missing = grid({ z: { revision: '4', width: 2, height: 2, offset: 0 } });
    expect(hasCompleteFigureSurfaceGrids(retainFigureSurfaceGrids([missing], resources))).toBe(
      false
    );
  });
  it('decodes arrays sent as base64 text', () => {
    const bytes = new Uint8Array(new Float32Array([1.5, -2]).buffer);
    const base64 = btoa(String.fromCharCode(...bytes));
    const text = grid({ z: { revision: '5', width: 2, height: 1, offset: 0, base64 } });
    const [decoded] = retainFigureSurfaceGrids([text], new Map());
    expect(Array.from(decoded.z.values!)).toEqual([1.5, -2]);
  });
});
//=============================================================================
describe('surface grid lighting', () => {
  it('keeps a far light direction and the normals under an identity view', () => {
    const prepared = prepareGridLighting(identity, {
      lights: [{ position: [0, 0, 2], color: [1, 0.5, 0.25], local: false }],
      ambientColor: [1, 1, 1],
      ambient: 0.3,
      diffuse: 0.6,
      specular: 0.9,
      exponent: 10,
      reflectance: 1,
    });
    expect(prepared.lightCount).toBe(1);
    expect(Array.from(prepared.lightValues.slice(0, 3))).toEqual([0, 0, 1]);
    expect(Array.from(prepared.lightColors.slice(0, 3))).toEqual([1, 0.5, 0.25]);
    expect(prepared.ambient[0]).toBeCloseTo(0.3);
    expect(Array.from(prepared.normalMatrix)).toEqual([1, 0, 0, 0, 1, 0, 0, 0, 1]);
  });
  it('moves a local light with the view', () => {
    const translated = [...identity];
    translated[12] = 5;
    const prepared = prepareGridLighting(translated, {
      lights: [{ position: [1, 2, 3], color: [1, 1, 1], local: true }],
      ambientColor: [1, 1, 1],
      ambient: 0,
      diffuse: 1,
      specular: 0,
      exponent: 1,
      reflectance: 1,
    });
    expect(Array.from(prepared.lightValues.slice(0, 3))).toEqual([6, 2, 3]);
    expect(prepared.lightLocal[0]).toBe(1);
  });
});
//=============================================================================
