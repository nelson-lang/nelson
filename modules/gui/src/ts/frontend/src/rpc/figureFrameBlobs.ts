//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { DrawPrimitive, FigureDisplayListResult } from './types';
//=============================================================================
// Blobs of the last streamed frame of one figure, by content revision.
export type FigureFrameBlobStore = Map<string, Uint8Array>;
//=============================================================================
export interface ResolvedFigureFrame {
  displayList: FigureDisplayListResult;
  // A blob was named by a revision the page does not hold.
  missing: boolean;
}
//=============================================================================
// Revision field of each blob a streamed primitive can carry, and the field it fills.
const BLOB_FIELDS = [
  { revision: 'pointsRev', field: 'pointsB64' },
  { revision: 'depthsRev', field: 'depthsB64' },
  { revision: 'dataRev', field: 'data' },
  { revision: 'rgbaRev', field: 'rgbaBytes' },
] as const;
//=============================================================================
// Fills the blobs a streamed frame names by revision from those of the previous streamed
// frame, then keeps only the blobs of this frame. A matrix-only frame keeps the store.
export function resolveFigureFrameBlobs(
  displayList: FigureDisplayListResult,
  store: FigureFrameBlobStore
): ResolvedFigureFrame {
  if (displayList.matrixOnly === true || !Array.isArray(displayList.primitives)) {
    return { displayList, missing: false };
  }
  const kept: FigureFrameBlobStore = new Map();
  let missing = false;
  const primitives = displayList.primitives.map((primitive): DrawPrimitive => {
    const source = primitive as unknown as Record<string, unknown>;
    if (!BLOB_FIELDS.some(({ revision }) => typeof source[revision] === 'string')) {
      return primitive;
    }
    const next: Record<string, unknown> = { ...source };
    for (const { revision, field } of BLOB_FIELDS) {
      const key = source[revision];
      if (typeof key !== 'string') continue;
      delete next[revision];
      const sent = source[field];
      if (sent instanceof Uint8Array) {
        kept.set(key, sent);
        continue;
      }
      if (sent instanceof ArrayBuffer) {
        kept.set(key, new Uint8Array(sent));
        continue;
      }
      const held = store.get(key) ?? kept.get(key);
      if (!held) {
        missing = true;
        continue;
      }
      kept.set(key, held);
      next[field] = field === 'rgbaBytes' ? exactBuffer(held) : held;
    }
    return next as unknown as DrawPrimitive;
  });
  store.clear();
  for (const [key, bytes] of kept) store.set(key, bytes);
  return { displayList: { ...displayList, primitives }, missing };
}
//=============================================================================
// The bytes as an ArrayBuffer of their own length.
function exactBuffer(bytes: Uint8Array): ArrayBuffer {
  if (
    bytes.byteOffset === 0 &&
    bytes.byteLength === bytes.buffer.byteLength &&
    bytes.buffer instanceof ArrayBuffer
  ) {
    return bytes.buffer;
  }
  return bytes.slice().buffer;
}
//=============================================================================
