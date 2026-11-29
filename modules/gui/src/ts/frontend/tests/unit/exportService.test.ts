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
import { bytesToBase64 } from '../../src/figure-renderer/exportService';
//=============================================================================
describe('bytesToBase64', () => {
  it('encodes an empty buffer and short ones with their padding', () => {
    expect(bytesToBase64(new Uint8Array(0))).toBe('');
    expect(bytesToBase64(new Uint8Array([77]))).toBe('TQ==');
    expect(bytesToBase64(new Uint8Array([77, 97]))).toBe('TWE=');
    expect(bytesToBase64(new Uint8Array([77, 97, 110]))).toBe('TWFu');
  });
  it('keeps every byte of a buffer larger than one chunk', () => {
    const bytes = new Uint8Array(100_003);
    for (let k = 0; k < bytes.length; k++) bytes[k] = (k * 31 + 7) & 255;
    const decoded = atob(bytesToBase64(bytes));
    expect(decoded.length).toBe(bytes.length);
    for (const k of [0, 1, 32_767, 32_768, 65_535, 65_536, 100_002]) {
      expect(decoded.charCodeAt(k)).toBe(bytes[k]);
    }
  });
});
//=============================================================================
