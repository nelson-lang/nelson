//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The mask of a block (nflow-3, format increment I4.4): params.mask is
//   { type?, description?, parameters: [ { name, prompt?, type?, evaluate?,
//     tunable?, value, options? } ], initialization?, display? }
// A block is masked if and only if params.mask is an object. The editor
// creates evaluated "edit" parameters only and keeps every other field of a
// mask it reads.
//=============================================================================
import * as FieldNames from '../FieldNames.js';
//=============================================================================
export type MaskParameter = Record<string, unknown> & { name?: unknown; value?: unknown };
export type BlockMask = Record<string, unknown> & { parameters?: unknown };
//=============================================================================
const isRecord = (value: unknown): value is Record<string, unknown> =>
  value !== null && typeof value === 'object' && !Array.isArray(value);
//=============================================================================
/** The mask of a block's params, or null when the block is not masked. */
export function maskOf(params: unknown): BlockMask | null {
  if (!isRecord(params)) return null;
  const mask = params[FieldNames.kMask];
  return isRecord(mask) ? (mask as BlockMask) : null;
}
//=============================================================================
/** True when the params carry a mask (params.mask is an object). */
export function isMaskedParams(params: unknown): boolean {
  return maskOf(params) !== null;
}
//=============================================================================
/** The parameters array of a mask (an empty array when it has none). */
export function maskParameterList(mask: unknown): unknown[] {
  return isRecord(mask) && Array.isArray(mask.parameters) ? mask.parameters : [];
}
//=============================================================================
/** An evaluated, tunable "edit" mask parameter (the prompt is the name). */
export function makeEditMaskParameter(name: string, value: unknown): MaskParameter {
  return { name, prompt: name, type: 'edit', evaluate: true, tunable: true, value };
}
//=============================================================================
/** The value a mask parameter stores for what the user typed: a number when
 *  the text is a finite number, else the text itself. */
export function parseMaskValue(text: string): number | string {
  const trimmed = text.trim();
  if (trimmed !== '') {
    const n = Number(trimmed);
    if (Number.isFinite(n)) return n;
  }
  return text;
}
//=============================================================================
/** The text shown for a mask parameter value. */
export function formatMaskValue(value: unknown): string {
  if (value === undefined || value === null) return '';
  if (typeof value === 'string') return value;
  if (typeof value === 'number' || typeof value === 'boolean') return String(value);
  try {
    return JSON.stringify(value);
  } catch (_e) {
    return String(value);
  }
}
//=============================================================================
/** Masks (checked) or unmasks the params: masking keeps an existing mask, else
 *  creates one without parameters; unmasking removes params.mask. */
export function setMasked(params: Record<string, unknown>, masked: boolean): void {
  if (masked) {
    if (!isRecord(params[FieldNames.kMask])) params[FieldNames.kMask] = { parameters: [] };
  } else {
    delete params[FieldNames.kMask];
  }
}
//=============================================================================
