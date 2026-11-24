//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it, vi } from 'vitest';
import type { DrawPrimitive } from '../../src/rpc/types';
import { closeCachedImageSource, paintFigure2D } from '../../src/panels/figureCanvasPainter';
//=============================================================================
function pointPairs(points: number[]): string {
  const bytes = new Uint8Array(new Float32Array(points).buffer);
  let text = '';
  bytes.forEach((value) => {
    text += String.fromCharCode(value);
  });
  return btoa(text);
}
function context(): CanvasRenderingContext2D {
  const method = vi.fn();
  return {
    arc: method,
    beginPath: method,
    clearRect: method,
    clip: method,
    closePath: method,
    drawImage: method,
    fill: method,
    fillRect: method,
    fillText: method,
    lineTo: method,
    moveTo: method,
    rect: method,
    restore: method,
    rotate: method,
    save: method,
    setLineDash: method,
    setTransform: method,
    stroke: method,
    strokeRect: method,
    translate: method,
  } as unknown as CanvasRenderingContext2D;
}
//=============================================================================
describe('paintFigure2D', () => {
  it('paints vector and cached raster primitives while preserving clip state', () => {
    const ctx = context();
    const image = document.createElement('canvas');
    const primitives = [
      { kind: 'rect', x: 0, y: 0, w: 100, h: 80, fill: '#fff' },
      { kind: 'clip', x: 2, y: 3, w: 90, h: 70 },
      { kind: 'image', imageId: 'frame', x: 4, y: 5, w: 6, h: 7 },
      {
        kind: 'polygon',
        count: 3,
        pointsB64: pointPairs([0, 0, 5, 0, 2, 3]),
        fill: '#f00',
        stroke: '#000',
        width: 2,
      },
      { kind: 'line', x1: 0, y1: 0, x2: 8, y2: 9, stroke: '#00f', width: 1, dash: [2, 1] },
      {
        kind: 'segments',
        count: 4,
        pointsB64: pointPairs([0, 0, 1, 1, 2, 2, 3, 3]),
        stroke: '#000',
        width: 1,
      },
      {
        kind: 'polyline',
        count: 3,
        pointsB64: pointPairs([0, 0, 2, 2, 4, 1]),
        stroke: '#000',
        width: 1,
      },
      {
        kind: 'text',
        text: 'title',
        x: 10,
        y: 12,
        color: '#000',
        size: 12,
        align: 'center',
        bold: true,
        rotation: 45,
      },
      { kind: 'rects', count: 1, data: 'AAAAAA==', fill: '#ccc', stroke: '#333', width: 1 },
      { kind: 'clipSave' },
      { kind: 'clipRestore' },
    ] as DrawPrimitive[];
    paintFigure2D(ctx, primitives, 100, 80, 2, new Map([['frame', { source: image }]]), {
      dx: 3,
      dy: 4,
    });
    expect(ctx.fillRect).toHaveBeenCalled();
    expect(ctx.drawImage).toHaveBeenCalledWith(image, 4, 5, 6, 7);
    expect(ctx.rotate).toHaveBeenCalled();
    expect(ctx.restore).toHaveBeenCalled();
  });

  it('closes image-bitmap-like cache entries when a frame is evicted', () => {
    const close = vi.fn();
    closeCachedImageSource({ source: { close } as unknown as CanvasImageSource });
    closeCachedImageSource();
    expect(close).toHaveBeenCalledOnce();
  });
});
//=============================================================================
