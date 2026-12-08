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
import { markerShapeUniforms, splitMarkerSprites } from '../../src/panels/figureMarkerSprites';
import { SYMBOL } from '../../src/panels/figureMarkers';
import type { DrawPrimitive } from '../../src/rpc/types';
//=============================================================================
const markers = (count: number, depths?: number[]): DrawPrimitive =>
  ({
    kind: 'points',
    shape: SYMBOL.Square,
    hasFace: true,
    hasEdge: true,
    edgeWidth: 2,
    count,
    data: new Uint8Array(count * 20),
    ...(depths ? { depthsB64: new Uint8Array(new Float32Array(depths).buffer) } : {}),
  } as DrawPrimitive);
//=============================================================================
describe('splitMarkerSprites', () => {
  it('takes the markers that carry their depth and leaves the rest in order', () => {
    const flatMarkers = markers(2);
    const deep = markers(3, [0.1, 0.2, 0.3]);
    const primitives: DrawPrimitive[] = [
      { kind: 'clipSave' },
      { kind: 'clip', x: 10, y: 20, w: 300, h: 200 },
      flatMarkers,
      deep,
      { kind: 'clipRestore' },
      markers(1, [0.5]),
    ];
    const { flat, batches } = splitMarkerSprites(primitives);
    expect(flat).toEqual([primitives[0], primitives[1], flatMarkers, primitives[4]]);
    expect(batches).toHaveLength(2);
    expect(batches[0].count).toBe(3);
    expect(batches[0].shape).toBe(SYMBOL.Square);
    expect(batches[0].edgeWidth).toBe(2);
    expect(batches[0].depths[1]).toBeCloseTo(0.2, 6);
    // The clip in force when the markers were drawn goes with them.
    expect(batches[0].clip).toEqual([10, 20, 300, 200]);
    expect(batches[1].clip).toBeNull();
  });

  it('keeps a batch flat when its depths do not cover a marker', () => {
    const broken = {
      ...markers(2),
      depthsB64: new Uint8Array(0),
    } as DrawPrimitive;
    const { flat, batches } = splitMarkerSprites([broken]);
    expect(flat).toEqual([broken]);
    expect(batches).toHaveLength(0);
  });

  it('reads base64 payloads too', () => {
    const data = btoa(String.fromCharCode(...new Uint8Array(20)));
    const depths = btoa(String.fromCharCode(...new Uint8Array(new Float32Array([0.25]).buffer)));
    const { batches } = splitMarkerSprites([
      { ...markers(1), data, depthsB64: depths } as DrawPrimitive,
    ]);
    expect(batches[0].depths[0]).toBe(0.25);
    expect(batches[0].data.byteLength).toBe(20);
  });
});
//=============================================================================
describe('markerShapeUniforms', () => {
  it('describes a disc, a polygon and a stroked glyph', () => {
    expect(markerShapeUniforms(SYMBOL.Circle).kind).toBe(0);
    const square = markerShapeUniforms(SYMBOL.Square);
    expect(square.kind).toBe(1);
    expect(square.count).toBe(4);
    expect(square.extent).toBeGreaterThan(1);
    const pentagram = markerShapeUniforms(SYMBOL.Pentagram);
    expect(pentagram.count).toBe(10);
    const star = markerShapeUniforms(SYMBOL.Star);
    expect(star.kind).toBe(2);
    expect(star.count).toBe(4);
    // Unit geometry: the first stroke of a star runs from -1 to 1 along x.
    expect(Array.from(star.segments.slice(0, 4))).toEqual([-1, 0, 1, 0]);
  });
  it('describes the horizontal and vertical line markers as one stroke', () => {
    const horizontal = markerShapeUniforms(SYMBOL.HorizontalLine);
    expect(horizontal.kind).toBe(2);
    expect(horizontal.count).toBe(1);
    expect(Array.from(horizontal.segments.slice(0, 4))).toEqual([-1, 0, 1, 0]);
    const vertical = markerShapeUniforms(SYMBOL.VerticalLine);
    expect(vertical.kind).toBe(2);
    expect(vertical.count).toBe(1);
    expect(Array.from(vertical.segments.slice(0, 4))).toEqual([0, -1, 0, 1]);
  });
});
//=============================================================================
