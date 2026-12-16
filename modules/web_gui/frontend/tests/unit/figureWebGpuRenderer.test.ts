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
import { isWebGpuAvailable, tryCreateWebGpuRenderer } from '../../src/panels/figureWebGpuRenderer';
//=============================================================================
type FakeBuffer = { destroy: ReturnType<typeof vi.fn> };
type FakePass = {
  draw: ReturnType<typeof vi.fn>;
  drawIndexed: ReturnType<typeof vi.fn>;
  end: ReturnType<typeof vi.fn>;
  setBindGroup: ReturnType<typeof vi.fn>;
  setIndexBuffer: ReturnType<typeof vi.fn>;
  setPipeline: ReturnType<typeof vi.fn>;
  setVertexBuffer: ReturnType<typeof vi.fn>;
  setViewport: ReturnType<typeof vi.fn>;
};
function createPass(): FakePass {
  return {
    draw: vi.fn(),
    drawIndexed: vi.fn(),
    end: vi.fn(),
    setBindGroup: vi.fn(),
    setIndexBuffer: vi.fn(),
    setPipeline: vi.fn(),
    setVertexBuffer: vi.fn(),
    setViewport: vi.fn(),
  };
}
function createBuffer(): FakeBuffer {
  return { destroy: vi.fn() };
}
function mesh(over: Partial<FigureWebGlMesh> = {}): FigureWebGlMesh {
  return {
    id: 1,
    revision: 'one',
    positions: new Float32Array([0, 0, 0, 1, 0, 0, 0, 1, 0]),
    vertexColors: new Float32Array([1, 0, 0, 1, 0, 1, 0, 1, 0, 0, 1, 1]),
    triangleIndices: new Uint16Array([0, 1, 2]),
    lineIndices: [0, 1, 1, 2],
    model: [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1],
    projection: [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1],
    viewport: [3, 5, 30, 20],
    lineColor: [0, 0, 0, 1],
    lineWidth: 2,
    drawFaces: true,
    ...over,
  };
}
//=============================================================================
let priorGpu: PropertyDescriptor | undefined;
beforeEach(() => {
  priorGpu = Object.getOwnPropertyDescriptor(navigator, 'gpu');
  vi.stubGlobal('GPUBufferUsage', { COPY_DST: 1, INDEX: 2, UNIFORM: 4, VERTEX: 8 });
  vi.stubGlobal('GPUTextureUsage', { RENDER_ATTACHMENT: 16 });
  vi.stubGlobal('GPUShaderStage', { FRAGMENT: 32, VERTEX: 64 });
});
afterEach(() => {
  if (priorGpu) Object.defineProperty(navigator, 'gpu', priorGpu);
  else delete (navigator as Navigator & { gpu?: unknown }).gpu;
  vi.unstubAllGlobals();
});
//=============================================================================
describe('WebGPU figure renderer', () => {
  it('reports missing support and leaves a canvas reusable when no adapter is available', async () => {
    expect(isWebGpuAvailable()).toBe(false);
    Object.defineProperty(navigator, 'gpu', {
      configurable: true,
      value: { getPreferredCanvasFormat: () => 'rgba8unorm', requestAdapter: async () => null },
    });
    const canvas = document.createElement('canvas');
    expect(isWebGpuAvailable()).toBe(true);
    await expect(tryCreateWebGpuRenderer(canvas)).resolves.toBeNull();
  });

  it('destroys a device if the canvas cannot acquire a WebGPU context', async () => {
    const device = { destroy: vi.fn() };
    Object.defineProperty(navigator, 'gpu', {
      configurable: true,
      value: {
        getPreferredCanvasFormat: () => 'rgba8unorm',
        requestAdapter: async () => ({ requestDevice: async () => device }),
      },
    });
    const canvas = document.createElement('canvas');
    vi.spyOn(canvas, 'getContext').mockReturnValue(null);
    await expect(tryCreateWebGpuRenderer(canvas)).resolves.toBeNull();
    expect(device.destroy).toHaveBeenCalledOnce();
  });

  it('builds pipelines and renders filled and wireframe meshes before releasing resources', async () => {
    const buffers: FakeBuffer[] = [];
    const pass = createPass();
    const texture = { createView: vi.fn(() => ({})), destroy: vi.fn() };
    const context = {
      configure: vi.fn(),
      getCurrentTexture: vi.fn(() => texture),
    };
    const device = {
      createBindGroup: vi.fn(() => ({})),
      createBindGroupLayout: vi.fn(() => ({})),
      createBuffer: vi.fn(() => {
        const next = createBuffer();
        buffers.push(next);
        return next;
      }),
      createCommandEncoder: vi.fn(() => ({
        beginRenderPass: vi.fn(() => pass),
        finish: vi.fn(() => ({})),
      })),
      createPipelineLayout: vi.fn(() => ({})),
      createRenderPipeline: vi.fn(() => ({})),
      createShaderModule: vi.fn(() => ({})),
      createTexture: vi.fn(() => texture),
      destroy: vi.fn(),
      lost: new Promise(() => undefined),
      queue: { submit: vi.fn(), writeBuffer: vi.fn() },
    };
    Object.defineProperty(navigator, 'gpu', {
      configurable: true,
      value: {
        getPreferredCanvasFormat: () => 'rgba8unorm',
        requestAdapter: async () => ({ requestDevice: async () => device }),
      },
    });
    const canvas = document.createElement('canvas');
    vi.spyOn(canvas, 'getContext').mockImplementation((kind) =>
      kind === 'webgpu' ? (context as unknown as RenderingContext) : null
    );

    const renderer = await tryCreateWebGpuRenderer(canvas);
    expect(renderer?.backend).toBe('webgpu');
    const filled = mesh();
    const wire = mesh({
      drawFaces: false,
      id: 2,
      revision: 'two',
      triangleIndexType: 'uint32',
      triangleIndices: [0, 1, 2],
      vertexColors: undefined,
    });
    renderer!.render([filled, wire], 100, 80, 2);
    renderer!.render([filled], 100, 80, 2);

    expect(canvas.width).toBe(200);
    expect(canvas.height).toBe(160);
    expect(context.configure).toHaveBeenCalledWith({
      alphaMode: 'premultiplied',
      device,
      format: 'rgba8unorm',
    });
    expect(pass.drawIndexed).toHaveBeenCalled();
    expect(pass.draw).toHaveBeenCalledWith(6, 2);
    expect(pass.setViewport).toHaveBeenCalledWith(6, 110, 60, 40, 0, 1);
    expect(device.queue.submit).toHaveBeenCalledTimes(2);

    renderer!.destroy();
    expect(device.destroy).toHaveBeenCalledOnce();
    expect(texture.destroy).toHaveBeenCalled();
    expect(buffers.some((buffer) => buffer.destroy.mock.calls.length > 0)).toBe(true);
  });
});
//=============================================================================
