//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it } from 'vitest';
import { decodeBinaryFigureFrame, isBinaryFigureFrame } from '../../src/rpc/binaryFrame';
import { decodePointPairs } from '../../src/panels/figureMarkers';
//=============================================================================
// Builds a frame the way the engine does: envelope, padded JSON header, aligned buffers.
function buildFrame(
  rpcFrameId: number,
  handle: number,
  header: Record<string, unknown>,
  payload: Uint8Array,
  leadingBytes = 0
): Uint8Array {
  let json = JSON.stringify(header);
  while (json.length % 4 !== 0) json += ' ';
  const headerBytes = new TextEncoder().encode(json);
  const frame = new Uint8Array(leadingBytes + 32 + headerBytes.length + payload.length);
  const view = new DataView(frame.buffer, leadingBytes);
  frame.set(new TextEncoder().encode('NLB1'), leadingBytes);
  view.setUint32(4, rpcFrameId, true);
  view.setBigInt64(8, BigInt(handle), true);
  view.setUint32(16, 41, true);
  frame.set(new TextEncoder().encode('NFB1'), leadingBytes + 24);
  view.setUint32(28, headerBytes.length, true);
  frame.set(headerBytes, leadingBytes + 32);
  frame.set(payload, leadingBytes + 32 + headerBytes.length);
  return frame.subarray(leadingBytes);
}
//=============================================================================
function meshPayload(): Uint8Array {
  const payload = new Uint8Array(12 + 4 + 8 + 8);
  new Float32Array(payload.buffer, 0, 3).set([1, 2, 3]);
  payload.set([255, 128, 0, 255], 12);
  new Uint16Array(payload.buffer, 16, 3).set([0, 0, 0]);
  new Uint32Array(payload.buffer, 24, 2).set([0, 0]);
  return payload;
}
const meshHeader = {
  width: 100,
  height: 80,
  primitives: [],
  webglMeshes: [
    {
      id: 0,
      revision: '7',
      positionsBin: [0, 12],
      vertexColorsBin: [12, 4],
      triangleIndicesBin: [16, 6],
      triangleIndexType: 'uint16',
      lineIndicesBin: [24, 8],
      lineIndexType: 'uint32',
    },
  ],
};
//=============================================================================
describe('binary figure frame', () => {
  it('rejects bytes that are not a frame', () => {
    expect(isBinaryFigureFrame(new Uint8Array(4))).toBe(false);
    expect(decodeBinaryFigureFrame(new TextEncoder().encode('x'.repeat(64)))).toBeNull();
  });
  it('reads the envelope and resolves mesh buffers as typed arrays', () => {
    const frame = decodeBinaryFigureFrame(buildFrame(5, 12, meshHeader, meshPayload()));
    expect(frame?.rpcFrameId).toBe(5);
    expect(frame?.handle).toBe(12);
    expect(frame?.sequence).toBe(41);
    expect(frame?.displayList.handle).toBe(12);
    const mesh = frame!.displayList.webglMeshes![0];
    expect(mesh.positions).toBeInstanceOf(Float32Array);
    expect(Array.from(mesh.positions as Float32Array)).toEqual([1, 2, 3]);
    expect(mesh.vertexColors).toBeInstanceOf(Uint8Array);
    expect(Array.from(mesh.vertexColors as Uint8Array)).toEqual([255, 128, 0, 255]);
    expect(mesh.triangleIndices).toBeInstanceOf(Uint16Array);
    expect(mesh.lineIndices).toBeInstanceOf(Uint32Array);
    expect((mesh as unknown as Record<string, unknown>).positionsBin).toBeUndefined();
  });
  it('copies mesh buffers when the frame is not aligned in its buffer', () => {
    const frame = decodeBinaryFigureFrame(buildFrame(0, 3, meshHeader, meshPayload(), 1));
    const mesh = frame!.displayList.webglMeshes![0];
    expect(Array.from(mesh.positions as Float32Array)).toEqual([1, 2, 3]);
    expect((mesh.positions as Float32Array).byteOffset % 4).toBe(0);
  });
  it('turns primitive blobs into standalone byte arrays the decoders accept', () => {
    const payload = new Uint8Array(16 + 4);
    new Float32Array(payload.buffer, 0, 4).set([1.5, 2.5, 3.5, 4.5]);
    payload.set([9, 8, 7, 6], 16);
    const header = {
      width: 10,
      height: 10,
      primitives: [
        { kind: 'polyline', count: 2, pointsBin: [0, 16], stroke: '#000', width: 1 },
        { kind: 'image', x: 0, y: 0, w: 1, h: 1, rgbaBin: [16, 4], imageWidth: 1, imageHeight: 1 },
      ],
    };
    const frame = decodeBinaryFigureFrame(buildFrame(0, 1, header, payload));
    const [polyline, image] = frame!.displayList.primitives;
    if (polyline.kind !== 'polyline' || image.kind !== 'image') throw new Error('unexpected kinds');
    expect(polyline.pointsB64).toBeInstanceOf(Uint8Array);
    expect((polyline.pointsB64 as Uint8Array).buffer.byteLength).toBe(16);
    expect(decodePointPairs(polyline.pointsB64, polyline.count)).toEqual([
      [1.5, 2.5],
      [3.5, 4.5],
    ]);
    expect(Array.from(new Uint8Array(image.rgbaBytes!))).toEqual([9, 8, 7, 6]);
  });
});
//=============================================================================
