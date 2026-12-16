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
import type { FigureWebGlMesh } from '../../src/rpc/types';
//=============================================================================
const mocks = vi.hoisted(() => ({
  createRenderer: vi.fn(),
  paint: vi.fn(),
  retainGeometry: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/panels/figureCanvasPainter', () => ({
  canCreateRgbaImageBitmap: () => false,
  figureBaseLayerPrimitives: (items: unknown[]) => items,
  figureTextOverlayPrimitives: (items: unknown[]) => items,
  imageCacheKey: () => '',
  paintFigure2D: mocks.paint,
  rgbaImageData: () => null,
}));
vi.mock('../../src/panels/figureWebGlGeometry', () => ({
  retainFigureWebGlGeometry: mocks.retainGeometry,
}));
vi.mock('../../src/panels/figureWebGlRenderer', () => ({
  createFigureWebGlRendererForCanvas: mocks.createRenderer,
}));
import {
  isNelsonFigureScene,
  renderNelsonFigureScene,
  sceneFigureHandle,
  type NelsonFigureScene,
} from '../../src/replayer/sceneReplayer';
//=============================================================================
function event(type: string, properties: Record<string, number>): Event {
  return Object.assign(new Event(type, { bubbles: true, cancelable: true }), properties);
}
function scene(overrides: Partial<NelsonFigureScene> = {}): NelsonFigureScene {
  return {
    format: 'nelson-figure',
    version: 1,
    width: 120,
    height: 80,
    primitives: [],
    ...overrides,
  };
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('createImageBitmap', vi.fn());
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockReturnValue(
    {} as CanvasRenderingContext2D
  );
  vi.stubGlobal('PointerEvent', Event);
  vi.spyOn(HTMLElement.prototype, 'setPointerCapture').mockImplementation(() => undefined);
  vi.spyOn(HTMLElement.prototype, 'releasePointerCapture').mockImplementation(() => undefined);
});
afterEach(() => {
  document.body.replaceChildren();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('scene replayer', () => {
  it('validates figure scenes and extracts a finite live handle', () => {
    expect(isNelsonFigureScene(null)).toBe(false);
    expect(
      isNelsonFigureScene({ format: 'nelson-figure', width: 1, height: 1, primitives: [] })
    ).toBe(true);
    expect(sceneFigureHandle(scene({ figureHandle: 4 }))).toBe(4);
    expect(sceneFigureHandle(scene({ handle: -1 }))).toBe(-1);
    expect(sceneFigureHandle(scene({ figureHandle: Number.NaN }))).toBe(-1);
  });

  it('replays a 2D scene, handles pan and zoom gestures, then destroys its stage', async () => {
    const container = document.createElement('div');
    const handle = await renderNelsonFigureScene(
      container,
      scene({
        rotatableAxes: [
          { handle: 1, is3d: false, interactive: true, rect: [0, 0, 1, 1], view: [0, 0] },
        ],
      })
    );
    const stage = container.firstElementChild as HTMLDivElement;
    expect(stage.querySelectorAll('canvas')).toHaveLength(1);
    expect(stage.style.cursor).toBe('grab');
    stage.dispatchEvent(event('pointerdown', { pointerId: 1, clientX: 5, clientY: 5 }));
    stage.dispatchEvent(event('pointermove', { pointerId: 1, clientX: 15, clientY: 10 }));
    stage.dispatchEvent(event('pointerup', { pointerId: 1, clientX: 15, clientY: 10 }));
    stage.dispatchEvent(event('wheel', { deltaY: -1, clientX: 5, clientY: 5 }));
    stage.dispatchEvent(event('dblclick', { clientX: 5, clientY: 5 }));
    expect(mocks.paint).toHaveBeenCalled();
    handle.destroy();
    expect(container.childElementCount).toBe(0);
  });

  it('composites and rotates a WebGL scene when its renderer is available', async () => {
    const renderer = { destroy: vi.fn(), render: vi.fn() };
    const identity = [1, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 1];
    mocks.createRenderer.mockResolvedValue(renderer);
    mocks.retainGeometry.mockReturnValue([
      {
        model: identity,
        projection: identity,
        positions: [0, 0, 0, 2, 2, 2],
        viewport: [0, 0, 120, 80],
      },
    ]);
    const container = document.createElement('div');
    const handle = await renderNelsonFigureScene(
      container,
      scene({
        is3d: true,
        webglMeshes: [{} as FigureWebGlMesh],
        rotatableAxes: [{ handle: 1, is3d: true, rect: [0, 0, 1, 1], view: [0, 0] }],
      })
    );
    const stage = container.firstElementChild as HTMLDivElement;
    expect(stage.querySelectorAll('canvas')).toHaveLength(3);
    stage.dispatchEvent(event('pointerdown', { pointerId: 2, clientX: 2, clientY: 2 }));
    stage.dispatchEvent(event('pointermove', { pointerId: 2, clientX: 20, clientY: 10 }));
    expect(renderer.render).toHaveBeenCalled();
    handle.destroy();
    expect(renderer.destroy).toHaveBeenCalledOnce();
  });

  it('reprojects v2 axes decorations and their mesh under the per-axes camera', async () => {
    const context = {
      beginPath: vi.fn(),
      clearRect: vi.fn(),
      closePath: vi.fn(),
      fill: vi.fn(),
      fillText: vi.fn(),
      lineTo: vi.fn(),
      moveTo: vi.fn(),
      restore: vi.fn(),
      rotate: vi.fn(),
      save: vi.fn(),
      setTransform: vi.fn(),
      stroke: vi.fn(),
      translate: vi.fn(),
    };
    vi.mocked(HTMLCanvasElement.prototype.getContext).mockReturnValue(
      context as unknown as CanvasRenderingContext2D
    );
    const renderer = { destroy: vi.fn(), render: vi.fn() };
    const identity = [1, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 1];
    mocks.createRenderer.mockResolvedValue(renderer);
    mocks.retainGeometry.mockReturnValue([
      {
        model: identity,
        projection: identity,
        positions: [0, 0, 0, 1, 1, 1],
        viewport: [0, 0, 120, 80],
      },
    ]);
    const container = document.createElement('div');
    const handle = await renderNelsonFigureScene(
      container,
      scene({
        version: 2,
        webglMeshes: [{} as FigureWebGlMesh],
        axes3d: [
          {
            model: identity,
            projection: identity,
            viewport: [0, 0, 120, 80],
            panes: {
              positions: [0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0],
              sizes: [2, 3],
            },
            grid: { segments: [0, 0, 0, 1, 0, 0] },
            box: { segments: [0, 0, 0, 0, 1, 0], color: 'red', width: 2 },
            labels: [
              { text: 'X', pos: [0, 0, 0], bold: true, italic: true, rotation: 45 },
              { text: 'Y', pos: [1, 1, 0] },
            ],
          },
        ],
      })
    );
    const stage = container.firstElementChild as HTMLDivElement;
    stage.dispatchEvent(event('pointerdown', { pointerId: 3, clientX: 5, clientY: 5 }));
    stage.dispatchEvent(event('pointermove', { pointerId: 3, clientX: 20, clientY: 10 }));
    stage.dispatchEvent(event('wheel', { deltaY: -1, clientX: 5, clientY: 5 }));
    stage.dispatchEvent(event('dblclick', { clientX: 5, clientY: 5 }));

    expect(context.fill).toHaveBeenCalled();
    expect(context.stroke).toHaveBeenCalled();
    expect(context.rotate).toHaveBeenCalledWith((-45 * Math.PI) / 180);
    expect(renderer.render).toHaveBeenCalled();
    handle.destroy();
  });

  it('uses a baked image for a newer scene format when no live renderer is usable', async () => {
    const context = { clearRect: vi.fn(), drawImage: vi.fn(), setTransform: vi.fn() };
    vi.mocked(HTMLCanvasElement.prototype.getContext).mockReturnValue(
      context as unknown as CanvasRenderingContext2D
    );
    vi.stubGlobal(
      'Image',
      class {
        src = '';
        decode(): Promise<void> {
          return Promise.resolve();
        }
      }
    );
    const container = document.createElement('div');
    const handle = await renderNelsonFigureScene(
      container,
      scene({ version: 3, softwareFallbackImage: 'data:image/png;base64,AA==' })
    );

    expect(context.drawImage).toHaveBeenCalled();
    expect(mocks.paint).not.toHaveBeenCalled();
    handle.destroy();
  });
});
//=============================================================================
