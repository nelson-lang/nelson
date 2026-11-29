//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The export page: it draws the figure frames the engine sends it and returns pictures.
// getframe and the image exports go through here, so they show what the screen shows.
import { onPush, rpc, takeFigureFrame } from '../rpc/client';
import { FigureImageRenderer } from './figureImage';
//=============================================================================
interface CaptureRequest {
  id: number;
  // Id of the binary frame sent just before this request.
  frame: number;
  width: number;
  height: number;
  // Size of the picture in pixels.
  outputWidth: number;
  outputHeight: number;
  pixelRatio: number;
  // Only what the GPU draws, on a transparent background.
  sceneOnly?: boolean;
}
//=============================================================================
const CHUNK = 0x8000;
// Base64 of a byte buffer, in pieces small enough for String.fromCharCode.
export function bytesToBase64(bytes: Uint8Array): string {
  let binary = '';
  for (let offset = 0; offset < bytes.length; offset += CHUNK) {
    binary += String.fromCharCode(...bytes.subarray(offset, offset + CHUNK));
  }
  return btoa(binary);
}
//=============================================================================
const canvasPng = (canvas: HTMLCanvasElement): Promise<Uint8Array> =>
  new Promise((resolve, reject) => {
    canvas.toBlob((blob) => {
      if (!blob) {
        reject(new Error('The picture could not be encoded.'));
        return;
      }
      blob.arrayBuffer().then((buffer) => resolve(new Uint8Array(buffer)), reject);
    }, 'image/png');
  });
//=============================================================================
// Answers the capture requests of the engine until the page goes away.
export function startFigureExportService(): () => void {
  const renderer = new FigureImageRenderer();
  // One picture at a time: the WebGL context is shared.
  let queue: Promise<void> = Promise.resolve();
  const capture = async (request: CaptureRequest): Promise<void> => {
    try {
      const frame = await takeFigureFrame(request.frame);
      const canvas = await renderer.render(frame, request.width, request.height, {
        pixelRatio: request.pixelRatio,
        outputWidth: request.outputWidth,
        outputHeight: request.outputHeight,
        sceneOnly: request.sceneOnly === true,
      });
      const image = bytesToBase64(await canvasPng(canvas));
      await rpc('export.result', { id: request.id, ok: true, image });
    } catch (error) {
      await rpc('export.result', {
        id: request.id,
        ok: false,
        error: error instanceof Error ? error.message : String(error),
      }).catch(() => undefined);
    }
  };
  const stop = onPush('export.capture', (payload) => {
    const request = payload as CaptureRequest;
    queue = queue.then(() => capture(request));
  });
  void rpc('export.ready').catch(() => undefined);
  return () => {
    stop();
    renderer.destroy();
  };
}
//=============================================================================
