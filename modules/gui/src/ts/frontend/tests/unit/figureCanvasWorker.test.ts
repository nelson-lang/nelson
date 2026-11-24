//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({ close: vi.fn(), paint: vi.fn() }));
//=============================================================================
vi.mock('../../src/panels/figureCanvasPainter', () => ({
  closeCachedImageSource: mocks.close,
  figureImageCacheKeys: () => [],
  imageCacheKey: () => null,
  paintFigure2D: mocks.paint,
  rgbaBytes: () => null,
  rgbaImageData: () => null,
  shouldRefreshRgbaImage: () => false,
}));
//=============================================================================
class FakeOffscreenCanvas {
  width = 0;
  height = 0;

  getContext(): OffscreenCanvasRenderingContext2D {
    return {
      createImageData: (width: number, height: number) => new ImageData(width, height),
      putImageData: vi.fn(),
    } as unknown as OffscreenCanvasRenderingContext2D;
  }
}
//=============================================================================
type WorkerListener = (event: { data: unknown }) => void;
let listeners: Map<string, WorkerListener>;
let worker: {
  addEventListener: (name: string, listener: WorkerListener) => void;
  postMessage: ReturnType<typeof vi.fn>;
  requestAnimationFrame: (callback: FrameRequestCallback) => number;
};
//=============================================================================
beforeEach(() => {
  listeners = new Map();
  worker = {
    addEventListener: (name, listener) => listeners.set(name, listener),
    postMessage: vi.fn(),
    requestAnimationFrame: (callback) => {
      setTimeout(() => callback(performance.now()), 0);
      return 1;
    },
  };
  vi.stubGlobal('self', worker);
  vi.stubGlobal('OffscreenCanvas', FakeOffscreenCanvas);
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.resetModules();
});
afterEach(() => {
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('figure canvas worker', () => {
  it('initializes canvases and paints the latest frame on the worker animation frame', async () => {
    await import('../../src/panels/figureCanvasWorker');
    const receive = listeners.get('message')!;
    receive({ data: { type: 'init', canvas: new FakeOffscreenCanvas() } });
    receive({ data: { type: 'initOverlay', canvas: new FakeOffscreenCanvas() } });
    receive({
      data: {
        type: 'frame',
        primitives: [],
        overlayPrimitives: [],
        width: 120,
        height: 80,
        dpr: 2,
        panOffset: { dx: 1, dy: 2 },
      },
    });
    await new Promise((resolve) => setTimeout(resolve, 10));
    expect(mocks.paint).toHaveBeenCalledTimes(2);
    expect(worker.postMessage).toHaveBeenCalledWith(
      expect.objectContaining({ type: 'painted', elapsedMs: expect.any(Number) })
    );
  });
});
//=============================================================================
