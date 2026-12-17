//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Draws one figure frame to a single canvas, without React: the layers the figure
// panel stacks on screen are painted by the same code and flattened in the same order.
import type {
  DrawPrimitive,
  FigureAxesCamera,
  FigureSurfaceGrid,
  FigureWebGlMesh,
  UIControl,
} from '../rpc/types';
import {
  figureFlatLayers,
  imageCacheKey,
  paintFigure2D,
  rgbaImageData,
  type CachedImageSource,
} from '../panels/figureCanvasPainter';
import { planFigureScene } from '../panels/figureGpuScene';
import { buttonIconUrl } from '../panels/buttonIcon';
import { controlToSvg } from '../panels/figureSvg';
import { ensureFigureFonts } from '../figureFonts';
import { clippedControlSvg, scrollBarsSvg } from '../panels/figureScroll';
import { retainFigureSurfaceGrids } from '../panels/figureSurfaceGrids';
import { retainFigureWebGlGeometry } from '../panels/figureWebGlGeometry';
import {
  createFigureWebGlRendererForCanvas,
  type FigureWebGlRenderer,
} from '../panels/figureWebGlRenderer';
//=============================================================================
export interface FigureImageScene {
  primitives: DrawPrimitive[];
  webglMeshes?: FigureWebGlMesh[];
  surfaceGrids?: FigureSurfaceGrid[];
  axesCameras?: FigureAxesCamera[];
  controls?: UIControl[];
}
//=============================================================================
// Scale of a picture, and its size in pixels when the caller rounds it its own way.
export interface FigureImageSize {
  pixelRatio: number;
  outputWidth?: number;
  outputHeight?: number;
  // Only the GPU scene, on a transparent background: a vector export lays it between
  // the flat parts it writes itself.
  sceneOnly?: boolean;
}
//=============================================================================
export class FigureImageError extends Error {}
//=============================================================================
const newCanvas = (width: number, height: number): HTMLCanvasElement => {
  const canvas = document.createElement('canvas');
  canvas.width = width;
  canvas.height = height;
  return canvas;
};
//=============================================================================
// Decoded sources of the images of one painted list, under the keys the painter asks for.
async function imageSources(primitives: DrawPrimitive[]): Promise<Map<string, CachedImageSource>> {
  const sources = new Map<string, CachedImageSource>();
  const loading: Promise<void>[] = [];
  let index = 0;
  for (const primitive of primitives) {
    if (primitive.kind !== 'image') continue;
    const key = imageCacheKey(primitive, index);
    index++;
    if (!key || sources.has(key)) continue;
    if (primitive.rgba || primitive.rgbaBytes) {
      const data = rgbaImageData(primitive);
      if (!data) continue;
      const canvas = newCanvas(data.width, data.height);
      canvas.getContext('2d')?.putImageData(data, 0, 0);
      sources.set(key, { source: canvas });
    } else if (primitive.image) {
      const image = new Image();
      image.src = primitive.image;
      sources.set(key, { source: image });
      loading.push(image.decode().catch(() => undefined));
    }
  }
  await Promise.all(loading);
  return sources;
}
//=============================================================================
// Draws the controls of a figure over its picture, with the faces the page gives them.
// On screen they are page elements: a picture has to draw them itself.
async function drawControls(
  target: CanvasRenderingContext2D,
  controls: UIControl[],
  width: number,
  height: number,
  pixelRatio: number
): Promise<void> {
  // A panel is already in the display list (background, border, title): its control
  // entry only makes it interactive on the live page.
  const faces = controls.filter((c) => c.style !== 'panel');
  const drawSvg = async (body: string[]): Promise<void> => {
    if (body.length === 0) return;
    const svg =
      `<svg xmlns="http://www.w3.org/2000/svg" width="${width * pixelRatio}" ` +
      `height="${height * pixelRatio}" viewBox="0 0 ${width} ${height}">` +
      body.join('') +
      '</svg>';
    const image = new Image();
    image.src = `data:image/svg+xml;charset=utf-8,${encodeURIComponent(svg)}`;
    await image.decode();
    target.drawImage(image, 0, 0);
  };
  // WebKit draws an SVG picture before the images inside it are loaded: a button icon is
  // drawn by the canvas, between the face and the label of its button.
  let body: string[] = [];
  for (const c of faces) {
    if (c.style === 'scrollbars') {
      body.push(clippedControlSvg(c, scrollBarsSvg(c, c.x, c.y)));
      continue;
    }
    const iconUrl = buttonIconUrl(c.icon);
    if (!iconUrl || !c.icon) {
      body.push(clippedControlSvg(c, controlToSvg(c)));
      continue;
    }
    body.push(clippedControlSvg(c, controlToSvg({ ...c, icon: undefined, text: '' })));
    await drawSvg(body);
    body = [];
    await drawButtonIcon(target, iconUrl, c, c.icon, pixelRatio);
    body.push(
      clippedControlSvg(
        c,
        controlToSvg({ ...c, style: 'pushbutton', icon: undefined, background: 'none' })
      )
    );
  }
  await drawSvg(body);
}
//=============================================================================
// The icon over the whole button, centred with its aspect ratio kept.
async function drawButtonIcon(
  target: CanvasRenderingContext2D,
  url: string,
  c: UIControl,
  icon: NonNullable<UIControl['icon']>,
  pixelRatio: number
): Promise<void> {
  const image = new Image();
  image.src = url;
  await image.decode();
  const scale = Math.min(c.w / icon.width, c.h / icon.height);
  const w = icon.width * scale;
  const h = icon.height * scale;
  const x = c.x + (c.w - w) / 2;
  const y = c.y + (c.h - h) / 2;
  target.drawImage(image, x * pixelRatio, y * pixelRatio, w * pixelRatio, h * pixelRatio);
}
//=============================================================================
// Renders figure frames to canvases. One instance keeps its WebGL context between frames.
export class FigureImageRenderer {
  private glCanvas: HTMLCanvasElement | null = null;
  private gl: FigureWebGlRenderer | null = null;
  //=============================================================================
  // The frame at `width` x `height` logical pixels, `pixelRatio` device pixels each.
  async render(
    scene: FigureImageScene,
    width: number,
    height: number,
    size: FigureImageSize
  ): Promise<HTMLCanvasElement> {
    await ensureFigureFonts();
    const pixelRatio = size.pixelRatio;
    const deviceWidth = Math.max(1, size.outputWidth ?? Math.round(width * pixelRatio));
    const deviceHeight = Math.max(1, size.outputHeight ?? Math.round(height * pixelRatio));
    const output = newCanvas(deviceWidth, deviceHeight);
    const target = output.getContext('2d');
    if (!target) throw new FigureImageError('No 2-D canvas context.');
    const meshes = scene.webglMeshes ?? [];
    const grids = scene.surfaceGrids ?? [];
    const gpuScene = meshes.length > 0 || grids.length > 0;
    const plan = planFigureScene(
      scene.primitives,
      meshes,
      grids,
      scene.axesCameras,
      width,
      height,
      gpuScene
    );
    const scratch = newCanvas(deviceWidth, deviceHeight);
    const flat = async (primitives: DrawPrimitive[]): Promise<void> => {
      const context = scratch.getContext('2d');
      if (!context || primitives.length === 0) return;
      const images = await imageSources(primitives);
      paintFigure2D(context, primitives, width, height, pixelRatio, images, null);
      target.drawImage(scratch, 0, 0);
    };
    const whole = size.sceneOnly !== true;
    const under = figureFlatLayers(plan.flat);
    if (whole) await flat(under.base);
    if (gpuScene) {
      const renderer = await this.webGl();
      renderer.render(
        retainFigureWebGlGeometry(plan.sceneMeshes, new Map()),
        width,
        height,
        pixelRatio,
        true,
        retainFigureSurfaceGrids(grids, new Map()),
        plan.markers
      );
      // Copied at once, pixel for pixel: the drawing buffer does not outlive this task.
      target.drawImage(this.glCanvas as HTMLCanvasElement, 0, 0);
    }
    if (!whole) return output;
    await flat(under.overlay);
    const over = figureFlatLayers(plan.over);
    await flat(over.base);
    await flat(over.overlay);
    await drawControls(target, scene.controls ?? [], width, height, pixelRatio);
    return output;
  }
  //=============================================================================
  destroy(): void {
    this.gl?.destroy();
    this.gl = null;
    this.glCanvas = null;
  }
  //=============================================================================
  private async webGl(): Promise<FigureWebGlRenderer> {
    if (this.gl) return this.gl;
    const canvas = newCanvas(1, 1);
    const renderer = await createFigureWebGlRendererForCanvas(canvas, 'webgl2');
    if (!renderer) throw new FigureImageError('WebGL 2 is not available.');
    this.glCanvas = canvas;
    this.gl = renderer;
    return renderer;
  }
}
//=============================================================================
