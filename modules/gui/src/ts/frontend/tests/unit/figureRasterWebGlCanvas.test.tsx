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
const mocks = vi.hoisted(() => ({ createRenderer: vi.fn(), measure: vi.fn() }));
//=============================================================================
vi.mock('../../src/panels/figureRasterWebGlRenderer', () => ({
  createFigureRasterWebGlRenderer: mocks.createRenderer,
}));
vi.mock('../../src/panels/figureCanvasProfile', () => ({
  measureFigureCanvas: (_calls: string, _duration: string, render: () => void) => {
    mocks.measure();
    render();
  },
}));
import { FigureRasterWebGlCanvas } from '../../src/panels/FigureRasterWebGlCanvas';
//=============================================================================
let host: HTMLDivElement;
let root: Root;
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('FigureRasterWebGlCanvas', () => {
  it('renders with WebGL and releases its renderer', async () => {
    const renderer = { destroy: vi.fn(), render: vi.fn() };
    const available = vi.fn();
    mocks.createRenderer.mockReturnValue(renderer);
    await act(async () =>
      root.render(
        <FigureRasterWebGlCanvas primitives={[]} width={320} height={200} onAvailable={available} />
      )
    );
    expect(host.querySelector('canvas[data-figure-layer="raster-webgl"]')).not.toBeNull();
    expect(renderer.render).toHaveBeenCalledWith([], 320, 200, expect.any(Number), null);
    expect(mocks.measure).toHaveBeenCalledOnce();
    expect(available).toHaveBeenCalledWith(true);
    act(() => root.unmount());
    expect(renderer.destroy).toHaveBeenCalledOnce();
    expect(available).toHaveBeenLastCalledWith(false);
  });

  it('reports an unavailable renderer after an initial render error', async () => {
    const renderer = {
      destroy: vi.fn(),
      render: vi.fn(() => {
        throw new Error('webgl lost');
      }),
    };
    const available = vi.fn();
    mocks.createRenderer.mockReturnValue(renderer);
    await act(async () =>
      root.render(
        <FigureRasterWebGlCanvas primitives={[]} width={10} height={10} onAvailable={available} />
      )
    );
    expect(renderer.destroy).toHaveBeenCalledOnce();
    expect(available).toHaveBeenLastCalledWith(false);
  });
});
//=============================================================================
