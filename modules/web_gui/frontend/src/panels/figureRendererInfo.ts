//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The renderer that draws the figures in this page, reported once to the engine so
// rendererinfo describes it: WebGL (on the GPU or a software rasterizer), or a 2D canvas
// when the page has no WebGL.
//=============================================================================
export type FigureGraphicsRenderer = 'WebGL' | 'WebGL Software' | 'Canvas';
export type FigureHardwareSupportLevel = 'Full' | 'Basic' | 'None';
//=============================================================================
export interface FigureRendererInfo {
  graphicsRenderer: FigureGraphicsRenderer;
  vendor: string;
  version: string;
  rendererDevice: string;
  hardwareSupportLevel: FigureHardwareSupportLevel;
  supportsGraphicsSmoothing: boolean;
  maxTextureSize: number;
  maxFrameBufferSize: number;
}
//=============================================================================
interface RendererCanvas {
  getContext?: (contextId: string, options?: Record<string, unknown>) => unknown;
}
//=============================================================================
type CanvasFactory = () => RendererCanvas | undefined;
//=============================================================================
// The part of a WebGL context read here (WebGL 1 and 2 share these names).
interface RendererGl {
  VENDOR: number;
  RENDERER: number;
  VERSION: number;
  MAX_TEXTURE_SIZE: number;
  MAX_RENDERBUFFER_SIZE: number;
  SAMPLES: number;
  MAX_SAMPLES?: number;
  getParameter(name: number): unknown;
  getExtension(name: string): unknown;
  getContextAttributes?(): { antialias?: boolean } | null;
}
//=============================================================================
const SOFTWARE_RASTERIZER = /swiftshader|llvmpipe|softpipe|software|basic render/i;
//=============================================================================
function defaultCanvasFactory(): RendererCanvas | undefined {
  if (typeof document === 'undefined') return undefined;
  return document.createElement('canvas') as unknown as RendererCanvas;
}
//=============================================================================
function context(
  canvas: RendererCanvas | undefined,
  name: string,
  options?: Record<string, unknown>
): RendererGl | null {
  try {
    return (canvas?.getContext?.(name, options) as RendererGl | null | undefined) ?? null;
  } catch {
    return null;
  }
}
//=============================================================================
function text(gl: RendererGl, name: number | undefined): string {
  if (name === undefined) return '';
  const value = gl.getParameter(name);
  return typeof value === 'string' ? value : '';
}
//=============================================================================
function count(gl: RendererGl, name: number | undefined): number {
  if (name === undefined) return 0;
  const value = gl.getParameter(name);
  return typeof value === 'number' && Number.isFinite(value) && value > 0 ? value : 0;
}
//=============================================================================
function releaseContext(gl: RendererGl): void {
  const lose = gl.getExtension('WEBGL_lose_context') as { loseContext?: () => void } | null;
  lose?.loseContext?.();
}
//=============================================================================
export function detectFigureRendererInfo(
  createCanvas: CanvasFactory = defaultCanvasFactory
): FigureRendererInfo {
  const canvas = createCanvas();
  let webGl2 = true;
  let gl = context(canvas, 'webgl2');
  if (!gl) {
    webGl2 = false;
    gl = context(canvas, 'webgl') ?? context(canvas, 'experimental-webgl');
  }
  if (!gl) {
    return {
      graphicsRenderer: 'Canvas',
      vendor: '',
      version: '',
      rendererDevice: '',
      hardwareSupportLevel: 'None',
      supportsGraphicsSmoothing: false,
      maxTextureSize: 0,
      maxFrameBufferSize: 0,
    };
  }
  // the unmasked names tell the GPU (or the software rasterizer) behind the browser
  const debug = gl.getExtension('WEBGL_debug_renderer_info') as {
    UNMASKED_VENDOR_WEBGL?: number;
    UNMASKED_RENDERER_WEBGL?: number;
  } | null;
  const vendor = text(gl, debug?.UNMASKED_VENDOR_WEBGL) || text(gl, gl.VENDOR);
  const rendererDevice = text(gl, debug?.UNMASKED_RENDERER_WEBGL) || text(gl, gl.RENDERER);
  const version = text(gl, gl.VERSION);
  const maxTextureSize = count(gl, gl.MAX_TEXTURE_SIZE);
  const maxFrameBufferSize = count(gl, gl.MAX_RENDERBUFFER_SIZE) || maxTextureSize;
  const samples = webGl2
    ? count(gl, gl.MAX_SAMPLES)
    : gl.getContextAttributes?.()?.antialias
      ? count(gl, gl.SAMPLES)
      : 0;
  releaseContext(gl);
  // A browser falls back to a software rasterizer without a usable GPU: it then refuses a
  // context that asks to fail on a major performance caveat.
  let software = SOFTWARE_RASTERIZER.test(rendererDevice);
  if (!software) {
    const probe = context(createCanvas(), webGl2 ? 'webgl2' : 'webgl', {
      failIfMajorPerformanceCaveat: true,
    });
    if (probe) {
      releaseContext(probe);
    } else {
      software = true;
    }
  }
  return {
    graphicsRenderer: software ? 'WebGL Software' : 'WebGL',
    vendor,
    version,
    rendererDevice,
    hardwareSupportLevel: software ? 'None' : webGl2 ? 'Full' : 'Basic',
    supportsGraphicsSmoothing: samples > 1,
    maxTextureSize,
    maxFrameBufferSize,
  };
}
//=============================================================================
let reported: Promise<void> | null = null;
//=============================================================================
// Sends the renderer of this page once ('graphics.setRendererInfo'). A failure is
// silent: rendererinfo then keeps answering 'None'.
export function reportFigureRendererInfo(
  send: (method: string, params: Record<string, unknown>) => Promise<unknown>,
  detect: () => FigureRendererInfo = detectFigureRendererInfo
): Promise<void> {
  if (!reported) {
    reported = Promise.resolve()
      .then(() => send('graphics.setRendererInfo', { ...detect() }))
      .then(
        () => undefined,
        () => undefined
      );
  }
  return reported;
}
//=============================================================================
export function resetFigureRendererInfoReportForTests(): void {
  reported = null;
}
//=============================================================================
