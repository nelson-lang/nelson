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
import type { DrawPrimitive, FigureDisplayListResult } from '../../src/rpc/types';
import { resolveFigureFrameBlobs, type FigureFrameBlobStore } from '../../src/rpc/figureFrameBlobs';
//=============================================================================
// A frame of primitives as the binary decoder hands it over.
function frame(primitives: Record<string, unknown>[], extra = {}): FigureDisplayListResult {
  return {
    width: 10,
    height: 10,
    primitives: primitives as unknown as DrawPrimitive[],
    ...extra,
  } as FigureDisplayListResult;
}
const markers = (data?: Uint8Array) => ({
  kind: 'points',
  shape: 0,
  hasFace: true,
  hasEdge: false,
  edgeWidth: 1,
  count: 1,
  dataRev: 'm1',
  ...(data ? { data } : {}),
});
const line = (rev: string, pointsB64?: Uint8Array) => ({
  kind: 'polyline',
  count: 2,
  stroke: '#000',
  width: 1,
  pointsRev: rev,
  ...(pointsB64 ? { pointsB64 } : {}),
});
const field = (list: FigureDisplayListResult, index: number, name: string): unknown =>
  (list.primitives[index] as unknown as Record<string, unknown>)[name];
//=============================================================================
describe('streamed frame blobs', () => {
  it('fills a blob named by the previous frame', () => {
    const store: FigureFrameBlobStore = new Map();
    const bytes = new Uint8Array([1, 2, 3, 4]);
    const first = resolveFigureFrameBlobs(frame([markers(bytes), line('l1', bytes)]), store);
    expect(first.missing).toBe(false);
    expect(field(first.displayList, 0, 'dataRev')).toBeUndefined();
    // Only the line changed: the marker batch comes without its bytes.
    const moved = new Uint8Array([5, 6, 7, 8]);
    const second = resolveFigureFrameBlobs(frame([markers(), line('l2', moved)]), store);
    expect(second.missing).toBe(false);
    expect(field(second.displayList, 0, 'data')).toBe(bytes);
    expect(field(second.displayList, 1, 'pointsB64')).toBe(moved);
  });
  it('keeps only the blobs of the latest frame', () => {
    const store: FigureFrameBlobStore = new Map();
    const bytes = new Uint8Array([1, 2, 3, 4]);
    resolveFigureFrameBlobs(frame([markers(bytes), line('l1', bytes)]), store);
    resolveFigureFrameBlobs(frame([markers(), line('l2', new Uint8Array(4))]), store);
    expect([...store.keys()].sort()).toEqual(['l2', 'm1']);
    // A frame without the marker batch drops it.
    resolveFigureFrameBlobs(frame([line('l2')]), store);
    expect([...store.keys()]).toEqual(['l2']);
    // A matrix-only frame redraws the previous primitives: the store stays.
    resolveFigureFrameBlobs(frame([], { matrixOnly: true }), store);
    expect([...store.keys()]).toEqual(['l2']);
  });
  it('reports a blob the page never received', () => {
    const store: FigureFrameBlobStore = new Map();
    const bytes = new Uint8Array([1, 2, 3, 4]);
    resolveFigureFrameBlobs(frame([line('l1', bytes)]), store);
    const next = resolveFigureFrameBlobs(frame([markers(), line('l1')]), store);
    expect(next.missing).toBe(true);
    expect(field(next.displayList, 0, 'data')).toBeUndefined();
    // What the frame could resolve is kept for the next one.
    expect(store.get('l1')).toBe(bytes);
  });
  it('gives image pixels back as an ArrayBuffer', () => {
    const store: FigureFrameBlobStore = new Map();
    const pixels = new Uint8Array([9, 8, 7, 6]).buffer;
    const image = { kind: 'image', x: 0, y: 0, w: 1, h: 1, imageWidth: 1, imageHeight: 1 };
    resolveFigureFrameBlobs(frame([{ ...image, rgbaRev: 'i1', rgbaBytes: pixels }]), store);
    const next = resolveFigureFrameBlobs(frame([{ ...image, rgbaRev: 'i1' }]), store);
    const rgba = field(next.displayList, 0, 'rgbaBytes');
    expect(rgba).toBeInstanceOf(ArrayBuffer);
    expect(Array.from(new Uint8Array(rgba as ArrayBuffer))).toEqual([9, 8, 7, 6]);
  });
});
//=============================================================================
