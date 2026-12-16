//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({
  createRenderer: vi.fn(),
  frames: [] as FrameRequestCallback[],
  retain: vi.fn((meshes: unknown[]) => meshes),
}));
//=============================================================================
vi.mock('../../src/panels/figureWebGlRenderer', () => ({
  createFigureWebGlRenderer: mocks.createRenderer,
  resolveRequestedBackend: () => 'webgl2',
}));
vi.mock('../../src/panels/figureWebGlGeometry', () => ({
  hasCompleteFigureWebGlGeometry: () => true,
  queueLatestWebGlAnimationFrame: (_queue: unknown[], next: unknown) => [next],
  retainFigureWebGlGeometry: mocks.retain,
  takePendingFigureWebGlAnimationFrame: () => undefined,
}));
vi.mock('../../src/panels/figureCanvasProfile', () => ({ recordFigureCanvasMeasurement: vi.fn() }));
import {
  FigureWebGlCanvas,
  shouldRetryWebGlPresentation,
} from '../../src/panels/FigureWebGlCanvas';
//=============================================================================
let host: HTMLDivElement;
let root: Root;
async function flush(): Promise<void> {
  for (let i = 0; i < 5; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function flushFrames(): void {
  const pending = mocks.frames.splice(0);
  pending.forEach((callback) => callback(performance.now()));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
    mocks.frames.push(callback);
    return mocks.frames.length;
  });
  vi.stubGlobal('cancelAnimationFrame', vi.fn());
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
  mocks.frames.splice(0);
});
//=============================================================================
describe('FigureWebGlCanvas', () => {
  it('identifies browsers that need a WebGL presentation retry', () => {
    expect(shouldRetryWebGlPresentation('Mozilla Firefox', '')).toBe(true);
    expect(shouldRetryWebGlPresentation('Mozilla Safari', 'Apple Computer, Inc.')).toBe(true);
    expect(shouldRetryWebGlPresentation('Mozilla Chrome', 'Google Inc.')).toBe(false);
  });

  it('renders retained and animation frames through the available WebGL backend', async () => {
    const renderer = { backend: 'webgl2' as const, destroy: vi.fn(), render: vi.fn() };
    const backend = vi.fn();
    mocks.createRenderer.mockResolvedValue(renderer);
    await act(async () =>
      root.render(
        <FigureWebGlCanvas
          handle={8}
          meshes={[]}
          width={300}
          height={200}
          onBackendChange={backend}
        />
      )
    );
    await flush();
    act(flushFrames);
    expect(host.querySelector('canvas')?.dataset.figureRenderer).toBe('webgl2');
    expect(renderer.render).toHaveBeenCalled();
    expect(backend).toHaveBeenCalledWith('webgl2');
    act(() => window.dispatchEvent(new CustomEvent('nelson:figure-webgl-frame:8', { detail: [] })));
    act(flushFrames);
    expect(mocks.retain).toHaveBeenCalled();
    act(() => root.unmount());
    expect(renderer.destroy).toHaveBeenCalledOnce();
  });

  it('falls back to the software image when no renderer can be created', async () => {
    const backend = vi.fn();
    mocks.createRenderer.mockResolvedValue(null);
    await act(async () =>
      root.render(
        <FigureWebGlCanvas
          handle={1}
          meshes={[]}
          width={10}
          height={10}
          softwareFallbackImage="data:image/png;base64,AA=="
          onBackendChange={backend}
        />
      )
    );
    await flush();
    expect(host.querySelector('img[data-figure-renderer="software"]')).not.toBeNull();
    expect(backend).toHaveBeenCalledWith('software');
  });
});
//=============================================================================
