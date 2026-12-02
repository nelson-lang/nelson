//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Pictures of figures in the browser: this page draws them itself, with the code
// that draws the figure on screen. The engine of this host cannot wait for a page.
import { FigureImageRenderer, type FigureImageSize } from '../figure-renderer/figureImage';
import type { FigureDisplayListResult } from '../rpc/types';
//=============================================================================
// Formats the browser encodes; any other one is converted by the engine.
export type FigurePictureType = 'image/png' | 'image/jpeg' | 'image/webp';
const PICTURE_TYPES: Record<string, FigurePictureType> = {
  png: 'image/png',
  jpg: 'image/jpeg',
  jpeg: 'image/jpeg',
  jfif: 'image/jpeg',
  webp: 'image/webp',
};
const VECTOR_EXTENSIONS = new Set(['svg', 'pdf']);
//=============================================================================
export function fileExtension(path: string): string {
  const name = path.slice(path.lastIndexOf('/') + 1);
  const dot = name.lastIndexOf('.');
  return dot > 0 ? name.slice(dot + 1).toLowerCase() : '';
}
//=============================================================================
// How a figure is written to `path`: by the engine (vector formats), by this page
// in the format itself, or by this page as PNG that the engine converts.
export function figureFileRoute(
  path: string
): { by: 'engine' } | { by: 'page'; type: FigurePictureType; convert: boolean } {
  const extension = fileExtension(path);
  if (VECTOR_EXTENSIONS.has(extension)) return { by: 'engine' };
  // Without extension the file is a PNG, as the engine names it.
  const type = extension === '' ? 'image/png' : PICTURE_TYPES[extension];
  return type
    ? { by: 'page', type, convert: false }
    : { by: 'page', type: 'image/png', convert: true };
}
//=============================================================================
let renderer: FigureImageRenderer | null = null;
async function figureCanvas(
  figure: FigureDisplayListResult,
  size: FigureImageSize = { pixelRatio: window.devicePixelRatio || 1 }
): Promise<HTMLCanvasElement> {
  renderer ??= new FigureImageRenderer();
  return renderer.render(figure, figure.width, figure.height, size);
}
//=============================================================================
// The figure as a PNG data URL.
export async function figurePictureUrl(figure: FigureDisplayListResult): Promise<string> {
  return (await figureCanvas(figure)).toDataURL('image/png');
}
//=============================================================================
// The figure encoded in one of the formats the browser writes.
export async function figurePictureBytes(
  figure: FigureDisplayListResult,
  type: FigurePictureType,
  size?: FigureImageSize
): Promise<Uint8Array> {
  const canvas = await figureCanvas(figure, size);
  const blob = await new Promise<Blob | null>((resolve) => canvas.toBlob(resolve, type, 0.75));
  if (!blob) throw new Error('The figure picture could not be encoded.');
  return new Uint8Array(await blob.arrayBuffer());
}
//=============================================================================
