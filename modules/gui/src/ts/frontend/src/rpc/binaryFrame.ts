//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type {
  DrawPrimitive,
  FigureDisplayListResult,
  FigureSurfaceGrid,
  FigureWebGlMesh,
} from './types';
//=============================================================================
// A binary figure frame: a 24-byte envelope, then a JSON header and raw buffers.
// The header is the display list with every blob replaced by [offset, length].
export interface BinaryFigureFrame {
  // 0 for a pushed frame, otherwise the id returned by the RPC that asked for it.
  rpcFrameId: number;
  handle: number;
  // Push sequence number the page acknowledges once the frame is processed.
  sequence: number;
  displayList: FigureDisplayListResult;
}
type BlobRef = [number, number];
type BinaryPrimitive = DrawPrimitive & {
  pointsBin?: BlobRef;
  depthsBin?: BlobRef;
  dataBin?: BlobRef;
  rgbaBin?: BlobRef;
};
type BinaryMesh = FigureWebGlMesh & {
  positionsBin?: BlobRef;
  vertexColorsBin?: BlobRef;
  triangleIndicesBin?: BlobRef;
  lineIndicesBin?: BlobRef;
};
const ENVELOPE_MAGIC = 'NLB1';
const FRAME_MAGIC = 'NFB1';
//=============================================================================
const magicAt = (bytes: Uint8Array, offset: number): string =>
  String.fromCharCode(bytes[offset], bytes[offset + 1], bytes[offset + 2], bytes[offset + 3]);
//=============================================================================
const isBlobRef = (value: unknown): value is BlobRef =>
  Array.isArray(value) && value.length === 2 && value.every((item) => typeof item === 'number');
//=============================================================================
export function isBinaryFigureFrame(bytes: Uint8Array): boolean {
  return bytes.byteLength >= 32 && magicAt(bytes, 0) === ENVELOPE_MAGIC;
}
//=============================================================================
export function decodeBinaryFigureFrame(bytes: Uint8Array): BinaryFigureFrame | null {
  if (!isBinaryFigureFrame(bytes) || magicAt(bytes, 24) !== FRAME_MAGIC) return null;
  const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  const rpcFrameId = view.getUint32(4, true);
  const handle = Number(view.getBigInt64(8, true));
  const sequence = view.getUint32(16, true);
  const headerLength = view.getUint32(28, true);
  const payloadStart = 32 + headerLength;
  if (payloadStart > bytes.byteLength) return null;
  let header: FigureDisplayListResult;
  try {
    header = JSON.parse(new TextDecoder().decode(bytes.subarray(32, payloadStart)));
  } catch {
    return null;
  }
  const payload = bytes.subarray(payloadStart);
  // Small primitive blobs are copied so they do not pin the whole frame buffer.
  const copyBytes = (ref: BlobRef): Uint8Array => payload.slice(ref[0], ref[0] + ref[1]);
  // Mesh buffers stay views on the frame when aligned; they go straight to the GPU.
  const typed = <T>(
    ref: BlobRef,
    bytesPerElement: number,
    make: (buffer: ArrayBufferLike, offset: number, length: number) => T
  ): T => {
    const offset = payload.byteOffset + ref[0];
    const count = Math.floor(ref[1] / bytesPerElement);
    if (offset % bytesPerElement === 0) return make(payload.buffer, offset, count);
    const copy = payload.slice(ref[0], ref[0] + count * bytesPerElement);
    return make(copy.buffer, 0, count);
  };
  const indices = (ref: BlobRef, type: string | undefined): Uint16Array | Uint32Array =>
    type === 'uint16'
      ? typed(ref, 2, (buffer, offset, length) => new Uint16Array(buffer, offset, length))
      : typed(ref, 4, (buffer, offset, length) => new Uint32Array(buffer, offset, length));
  if (Array.isArray(header.primitives)) {
    header.primitives = (header.primitives as BinaryPrimitive[]).map((primitive) => {
      const { pointsBin, depthsBin, dataBin, rgbaBin, ...rest } = primitive;
      const resolved = rest as Record<string, unknown>;
      if (isBlobRef(pointsBin)) resolved.pointsB64 = copyBytes(pointsBin);
      if (isBlobRef(depthsBin)) resolved.depthsB64 = copyBytes(depthsBin);
      if (isBlobRef(dataBin)) resolved.data = copyBytes(dataBin);
      if (isBlobRef(rgbaBin)) resolved.rgbaBytes = copyBytes(rgbaBin).buffer;
      return resolved as DrawPrimitive;
    });
  }
  if (Array.isArray(header.webglMeshes)) {
    header.webglMeshes = (header.webglMeshes as BinaryMesh[]).map((mesh) => {
      const { positionsBin, vertexColorsBin, triangleIndicesBin, lineIndicesBin, ...rest } = mesh;
      const resolved = rest as FigureWebGlMesh;
      if (isBlobRef(positionsBin)) {
        resolved.positions = typed(
          positionsBin,
          4,
          (buffer, offset, length) => new Float32Array(buffer, offset, length)
        );
      }
      if (isBlobRef(vertexColorsBin)) {
        resolved.vertexColors = typed(
          vertexColorsBin,
          1,
          (buffer, offset, length) => new Uint8Array(buffer, offset, length)
        );
      }
      if (isBlobRef(triangleIndicesBin)) {
        resolved.triangleIndices = indices(triangleIndicesBin, mesh.triangleIndexType);
      }
      if (isBlobRef(lineIndicesBin)) {
        resolved.lineIndices = indices(lineIndicesBin, mesh.lineIndexType);
      }
      return resolved;
    });
  }
  header.handle = handle;
  if (Array.isArray(header.surfaceGrids)) {
    // Grid arrays go to float textures, colormaps to byte textures.
    const floats = (ref: BlobRef): Float32Array =>
      typed(ref, 4, (buffer, offset, length) => new Float32Array(buffer, offset, length));
    header.surfaceGrids = header.surfaceGrids.map((grid): FigureSurfaceGrid => {
      const next = { ...grid };
      for (const name of ['x', 'y', 'z', 'color'] as const) {
        const channel = next[name];
        if (channel && channel !== 'z' && isBlobRef(channel.bin)) {
          const { bin, ...rest } = channel;
          (next[name] as unknown) = { ...rest, values: floats(bin) };
        }
      }
      if (next.colormap && isBlobRef(next.colormap.bin)) {
        const { bin, ...rest } = next.colormap;
        next.colormap = { ...rest, values: copyBytes(bin) };
      }
      if (next.texture && isBlobRef(next.texture.bin)) {
        const { bin, ...rest } = next.texture;
        next.texture = { ...rest, values: copyBytes(bin) };
      }
      return next;
    });
  }
  return { rpcFrameId, handle, sequence, displayList: header };
}
//=============================================================================
