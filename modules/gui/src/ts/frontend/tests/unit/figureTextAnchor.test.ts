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
import { devicePixelTextAnchor } from '../../src/panels/figureCanvasPainter';
//=============================================================================
function context(a: number, d: number, e = 0, f = 0, b = 0, c = 0) {
  return { getTransform: () => ({ a, b, c, d, e, f } as DOMMatrix) };
}
//=============================================================================
describe('devicePixelTextAnchor', () => {
  it('puts the anchor on the nearest device pixel at a 125 % scale', () => {
    const ctx = context(1.25, 1.25);
    // 150 -> 187.5 device pixels: a half pixel goes right
    expect(devicePixelTextAnchor(ctx, 150, 100)).toEqual([188 / 1.25, 125 / 1.25]);
    // 150.4 -> 188
    expect(devicePixelTextAnchor(ctx, 150.4, 100)[0]).toBeCloseTo(188 / 1.25, 12);
    // 150.8 -> 188.5 -> 189
    expect(devicePixelTextAnchor(ctx, 150.8, 100)[0]).toBeCloseTo(189 / 1.25, 12);
  });
  it('sends a half pixel up, toward the top of the canvas', () => {
    const ctx = context(1.25, 1.25);
    // 99.6 -> 124.5 device pixels from the top: up to 124
    expect(devicePixelTextAnchor(ctx, 0, 99.6)[1]).toBeCloseTo(124 / 1.25, 12);
    // 99.2 -> 124 stays
    expect(devicePixelTextAnchor(ctx, 0, 99.2)[1]).toBeCloseTo(124 / 1.25, 12);
    // 100.4 -> 125.5 -> 125
    expect(devicePixelTextAnchor(ctx, 0, 100.4)[1]).toBeCloseTo(125 / 1.25, 12);
  });
  it('keeps the translation of a panned canvas', () => {
    const ctx = context(2, 2, 3, 5);
    // 10.3 * 2 + 3 = 23.6 -> 24 ; 7.2 * 2 + 5 = 19.4 -> 19
    expect(devicePixelTextAnchor(ctx, 10.3, 7.2)).toEqual([(24 - 3) / 2, (19 - 5) / 2]);
  });
  it('leaves a turned or flipped transform and a context without transform alone', () => {
    expect(devicePixelTextAnchor(context(1, 1, 0, 0, 0.5, 0), 10.3, 7.2)).toEqual([10.3, 7.2]);
    expect(devicePixelTextAnchor(context(1, -1), 10.3, 7.2)).toEqual([10.3, 7.2]);
    expect(devicePixelTextAnchor({} as never, 10.3, 7.2)).toEqual([10.3, 7.2]);
  });
});
//=============================================================================
