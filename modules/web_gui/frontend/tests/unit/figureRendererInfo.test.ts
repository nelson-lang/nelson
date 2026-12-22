//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, describe, expect, it, vi } from 'vitest';
import {
  detectFigureRendererInfo,
  reportFigureRendererInfo,
  resetFigureRendererInfoReportForTests,
} from '../../src/panels/figureRendererInfo';
//=============================================================================
const GL = {
  VENDOR: 1,
  RENDERER: 2,
  VERSION: 3,
  MAX_TEXTURE_SIZE: 4,
  MAX_RENDERBUFFER_SIZE: 5,
  SAMPLES: 6,
  MAX_SAMPLES: 7,
};
const UNMASKED_VENDOR = 101;
const UNMASKED_RENDERER = 102;
//=============================================================================
function fakeGl(device: string, parameters: Record<number, unknown> = {}) {
  const values: Record<number, unknown> = {
    [GL.VENDOR]: 'WebKit',
    [GL.RENDERER]: 'WebKit WebGL',
    [GL.VERSION]: 'WebGL 2.0 (OpenGL ES 3.0 Chromium)',
    [GL.MAX_TEXTURE_SIZE]: 16384,
    [GL.MAX_RENDERBUFFER_SIZE]: 8192,
    [GL.MAX_SAMPLES]: 4,
    [UNMASKED_VENDOR]: 'Google Inc. (Qualcomm)',
    [UNMASKED_RENDERER]: device,
    ...parameters,
  };
  return {
    ...GL,
    getParameter: (name: number) => values[name],
    getExtension: (name: string) =>
      name === 'WEBGL_debug_renderer_info'
        ? { UNMASKED_VENDOR_WEBGL: UNMASKED_VENDOR, UNMASKED_RENDERER_WEBGL: UNMASKED_RENDERER }
        : name === 'WEBGL_lose_context'
          ? { loseContext: () => undefined }
          : null,
  };
}
//=============================================================================
// A canvas factory: getContext answers the context types listed, and refuses a context
// asking to fail on a major performance caveat when the GPU is software.
function canvases(device: string | null, types: string[], software = false) {
  return () => ({
    getContext: (name: string, options?: Record<string, unknown>) => {
      if (device === null || !types.includes(name)) return null;
      if (software && options?.failIfMajorPerformanceCaveat) return null;
      return fakeGl(device);
    },
  });
}
//=============================================================================
describe('figure renderer information', () => {
  afterEach(() => resetFigureRendererInfoReportForTests());

  it('reports the GPU behind WebGL 2', () => {
    const info = detectFigureRendererInfo(canvases('ANGLE (Qualcomm Adreno)', ['webgl2']));
    expect(info).toEqual({
      graphicsRenderer: 'WebGL',
      vendor: 'Google Inc. (Qualcomm)',
      version: 'WebGL 2.0 (OpenGL ES 3.0 Chromium)',
      rendererDevice: 'ANGLE (Qualcomm Adreno)',
      hardwareSupportLevel: 'Full',
      supportsGraphicsSmoothing: true,
      maxTextureSize: 16384,
      maxFrameBufferSize: 8192,
    });
  });

  it('flags a software rasterizer by name or by the performance caveat', () => {
    const named = detectFigureRendererInfo(canvases('ANGLE (SwiftShader Device)', ['webgl2']));
    expect(named.graphicsRenderer).toBe('WebGL Software');
    expect(named.hardwareSupportLevel).toBe('None');
    const caveat = detectFigureRendererInfo(canvases('Generic GPU', ['webgl2'], true));
    expect(caveat.graphicsRenderer).toBe('WebGL Software');
  });

  it('falls back to WebGL 1 with a basic support level', () => {
    const info = detectFigureRendererInfo(canvases('ANGLE (Intel)', ['webgl']));
    expect(info.graphicsRenderer).toBe('WebGL');
    expect(info.hardwareSupportLevel).toBe('Basic');
  });

  it('reports a 2D canvas when the page has no WebGL', () => {
    const info = detectFigureRendererInfo(canvases(null, []));
    expect(info.graphicsRenderer).toBe('Canvas');
    expect(info.maxTextureSize).toBe(0);
  });

  it('sends the renderer once and ignores a failed send', async () => {
    const send = vi.fn().mockRejectedValue(new Error('offline'));
    const detect = () => detectFigureRendererInfo(canvases(null, []));
    await reportFigureRendererInfo(send, detect);
    await reportFigureRendererInfo(send, detect);
    expect(send).toHaveBeenCalledTimes(1);
    expect(send).toHaveBeenCalledWith(
      'graphics.setRendererInfo',
      expect.objectContaining({ graphicsRenderer: 'Canvas' })
    );
  });
});
//=============================================================================
