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
import { createFigureRasterWebGlRenderer } from '../../src/panels/figureRasterWebGlRenderer';
//=============================================================================
function createWebGl2Context() {
  const texture = () => ({});
  return {
    ARRAY_BUFFER: 1,
    BLEND: 2,
    CLAMP_TO_EDGE: 3,
    COLOR_BUFFER_BIT: 4,
    COMPILE_STATUS: 5,
    DEPTH_TEST: 6,
    FLOAT: 7,
    FRAGMENT_SHADER: 8,
    LINK_STATUS: 9,
    NEAREST: 10,
    ONE_MINUS_SRC_ALPHA: 11,
    RGBA: 12,
    SCISSOR_TEST: 13,
    SRC_ALPHA: 14,
    STATIC_DRAW: 15,
    TEXTURE0: 16,
    TEXTURE_2D: 17,
    TEXTURE_MAG_FILTER: 18,
    TEXTURE_MIN_FILTER: 19,
    TEXTURE_WRAP_S: 20,
    TEXTURE_WRAP_T: 21,
    TRIANGLE_STRIP: 22,
    UNPACK_ALIGNMENT: 23,
    UNSIGNED_BYTE: 24,
    VERTEX_SHADER: 25,
    activeTexture: vi.fn(),
    attachShader: vi.fn(),
    bindBuffer: vi.fn(),
    bindTexture: vi.fn(),
    bindVertexArray: vi.fn(),
    blendFunc: vi.fn(),
    bufferData: vi.fn(),
    clear: vi.fn(),
    clearColor: vi.fn(),
    compileShader: vi.fn(),
    createBuffer: vi.fn(() => ({})),
    createProgram: vi.fn(() => ({})),
    createShader: vi.fn(() => ({})),
    createTexture: vi.fn(texture),
    createVertexArray: vi.fn(() => ({})),
    deleteBuffer: vi.fn(),
    deleteProgram: vi.fn(),
    deleteShader: vi.fn(),
    deleteTexture: vi.fn(),
    deleteVertexArray: vi.fn(),
    disable: vi.fn(),
    drawArrays: vi.fn(),
    enable: vi.fn(),
    enableVertexAttribArray: vi.fn(),
    getProgramInfoLog: vi.fn(() => ''),
    getProgramParameter: vi.fn(() => true),
    getShaderInfoLog: vi.fn(() => ''),
    getShaderParameter: vi.fn(() => true),
    getUniformLocation: vi.fn(() => ({})),
    linkProgram: vi.fn(),
    pixelStorei: vi.fn(),
    scissor: vi.fn(),
    shaderSource: vi.fn(),
    texImage2D: vi.fn(),
    texParameteri: vi.fn(),
    texSubImage2D: vi.fn(),
    uniform1i: vi.fn(),
    uniform2f: vi.fn(),
    uniform4f: vi.fn(),
    uniform4fv: vi.fn(),
    useProgram: vi.fn(),
    vertexAttribPointer: vi.fn(),
    viewport: vi.fn(),
  };
}
function canvasWith(context: unknown): HTMLCanvasElement {
  const canvas = document.createElement('canvas');
  vi.spyOn(canvas, 'getContext').mockImplementation(((kind: string) =>
    kind === 'webgl2' ? context : null) as unknown as typeof canvas.getContext);
  return canvas;
}
function image(id: string): Extract<DrawPrimitive, { kind: 'image' }> {
  return {
    kind: 'image',
    imageHeight: 1,
    imageId: id,
    imageWidth: 1,
    rgbaBytes: new Uint8Array([1, 2, 3, 4]).buffer,
    w: 4,
    x: 2,
    y: 3,
    h: 5,
  };
}
//=============================================================================
describe('WebGL raster figure renderer', () => {
  it('returns no renderer when a canvas cannot allocate WebGL2', () => {
    expect(createFigureRasterWebGlRenderer(canvasWith(null))).toBeNull();
  });

  it('renders clipped fills and cached raster images through the texture ring', () => {
    const gl = createWebGl2Context();
    const canvas = canvasWith(gl);
    const renderer = createFigureRasterWebGlRenderer(canvas);
    expect(renderer?.backend).toBe('webgl2');
    const primitives: DrawPrimitive[] = [
      { kind: 'clip', x: 1, y: 2, w: 8, h: 6 },
      { kind: 'clipSave' },
      { fill: '#ff0080', h: 3, kind: 'rect', w: 4, x: 1, y: 2 },
      { fill: 'rgba(1, 2, 3, 0.5)', h: 1, kind: 'rect', w: 2, x: 5, y: 1 },
      image('one'),
      { kind: 'clipRestore' },
    ];
    renderer!.render(primitives, 10, 8, 2, { dx: 4, dy: 5 });
    renderer!.render(primitives, 10, 8, 2, { dx: 4, dy: 5 });
    renderer!.render([{ kind: 'clip', x: 0, y: 0, w: 10, h: 8 }, image('two')], 10, 8, 1, null);
    renderer!.render([{ kind: 'clip', x: 0, y: 0, w: 10, h: 8 }, image('three')], 10, 8, 1, null);
    renderer!.render([], 10, 8, 1, null);

    expect(canvas.width).toBe(10);
    expect(canvas.height).toBe(8);
    expect(gl.texImage2D).toHaveBeenCalled();
    expect(gl.texSubImage2D).toHaveBeenCalled();
    expect(gl.scissor).toHaveBeenCalledWith(2, 0, 16, 12);
    expect(gl.drawArrays).toHaveBeenCalled();
    expect(gl.deleteTexture).toHaveBeenCalled();
    renderer!.destroy();
    expect(gl.deleteProgram).toHaveBeenCalledOnce();
  });
});
//=============================================================================
