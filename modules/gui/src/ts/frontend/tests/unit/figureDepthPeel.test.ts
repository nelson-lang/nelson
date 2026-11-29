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
import {
  boxPixelRect,
  DepthPeeler,
  nextLayerCount,
  PEEL_LAYERS_MAX,
  PEEL_LAYERS_MIN,
  peelFrameScale,
  peelMaxScale,
  seeThroughDraw,
  unionRect,
} from '../../src/panels/figureDepthPeel';
//=============================================================================
const identity = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
//=============================================================================
describe('see-through groups', () => {
  it('draws a lone object by itself, whatever the context', () => {
    expect(seeThroughDraw(1, true)).toBe('alone');
    expect(seeThroughDraw(1, false)).toBe('alone');
  });

  it('peels objects that overlap when the context can, and sorts them otherwise', () => {
    expect(seeThroughDraw(2, true)).toBe('peeled');
    expect(seeThroughDraw(3, true)).toBe('peeled');
    expect(seeThroughDraw(2, false)).toBe('sorted');
  });

  it('cannot peel without a stencil buffer or when the context throws', () => {
    const link = () => ({} as WebGLProgram);
    const noStencil = {
      getContextAttributes: () => ({ stencil: false }),
    } as unknown as WebGL2RenderingContext;
    expect(DepthPeeler.create(noStencil, link)).toBeNull();
    expect(DepthPeeler.create({} as WebGL2RenderingContext, link)).toBeNull();
  });
});
//=============================================================================
describe('peeled layer size', () => {
  it('holds two samples per pixel side while the targets stay small', () => {
    expect(peelMaxScale(560, 420)).toBe(2);
    expect(peelMaxScale(700, 525)).toBe(2);
    expect(peelMaxScale(2400, 1600)).toBe(1);
    expect(peelMaxScale(100, 100, 1000)).toBe(1);
  });

  it('peels two samples per pixel side only while the frame work stays small', () => {
    expect(peelFrameScale(2, 300 * 300, 8)).toBe(2);
    expect(peelFrameScale(2, 500 * 400, 8)).toBe(1);
    expect(peelFrameScale(2, 500 * 400, 4)).toBe(2);
    expect(peelFrameScale(1, 10 * 10, 2)).toBe(1);
  });
});
//=============================================================================
describe('peeled pixels', () => {
  it('covers the projected box, grown by the margin, inside the viewport', () => {
    // Unit box seen through the identity view fills [-1, 1] of x and y.
    const box = [-0.5, 0.5, -0.5, 0.5, -0.5, 0.5];
    expect(boxPixelRect(box, identity, identity, [10, 20, 100, 200], 2)).toEqual([33, 68, 87, 172]);
    const wide = [-3, 3, -3, 3, 0, 0];
    expect(boxPixelRect(wide, identity, identity, [10, 20, 100, 200])).toEqual([10, 20, 110, 220]);
  });

  it('is the whole viewport when the box reaches behind the eye', () => {
    // A projection whose w is the negated z, so points with positive z are behind.
    const projection = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, -1, 0, 0, 0, 0];
    const box = [-1, 1, -1, 1, -2, 1];
    expect(boxPixelRect(box, identity, projection, [0, 0, 64, 32])).toEqual([0, 0, 64, 32]);
  });

  it('is empty when the box lies outside the viewport', () => {
    const box = [5, 6, 5, 6, 0, 0];
    const rect = boxPixelRect(box, identity, identity, [0, 0, 100, 100], 0);
    expect(rect[2] - rect[0]).toBe(0);
  });

  it('joins rectangles, an empty one adding nothing', () => {
    expect(unionRect([0, 0, 10, 10], [5, 2, 20, 8])).toEqual([0, 0, 20, 10]);
    expect(unionRect([0, 0, 0, 0], [5, 2, 20, 8])).toEqual([5, 2, 20, 8]);
    expect(unionRect([5, 2, 20, 8], [3, 3, 3, 3])).toEqual([5, 2, 20, 8]);
  });
});
//=============================================================================
describe('layer count', () => {
  it('keeps the count while a result is missing', () => {
    expect(nextLayerCount(PEEL_LAYERS_MAX, [true, null, false])).toBe(PEEL_LAYERS_MAX);
    expect(nextLayerCount(5, [true, true])).toBe(5);
  });

  it('keeps one spare layer past the last filled one', () => {
    const filled = [true, true, true, true, false, false, false, false];
    expect(nextLayerCount(8, filled)).toBe(5);
    expect(nextLayerCount(5, [true, true, false, false, false])).toBe(3);
  });

  it('never peels fewer than the minimum', () => {
    expect(nextLayerCount(8, new Array(8).fill(false))).toBe(PEEL_LAYERS_MIN);
    expect(nextLayerCount(3, [true, false, false])).toBe(PEEL_LAYERS_MIN);
  });

  it('peels all layers again when the last one drawn was filled', () => {
    expect(nextLayerCount(3, [true, true, true])).toBe(PEEL_LAYERS_MAX);
    expect(nextLayerCount(PEEL_LAYERS_MAX, new Array(PEEL_LAYERS_MAX).fill(true))).toBe(
      PEEL_LAYERS_MAX
    );
  });
});
//=============================================================================
