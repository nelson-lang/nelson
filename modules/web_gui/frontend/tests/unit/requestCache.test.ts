//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it, vi } from 'vitest';
import { cachedRequest } from '../../src/editor/requestCache';
//=============================================================================
describe('cachedRequest', () => {
  it('shares one request per key', async () => {
    const cache = new Map<string, Promise<string>>();
    const load = vi.fn().mockResolvedValue('x = 5');
    expect(await cachedRequest(cache, 'x', load)).toBe('x = 5');
    expect(await cachedRequest(cache, 'x', load)).toBe('x = 5');
    expect(load).toHaveBeenCalledTimes(1);
  });
  it('asks again after a failure', async () => {
    const cache = new Map<string, Promise<string>>();
    const load = vi.fn().mockRejectedValueOnce(new Error('busy')).mockResolvedValue('x = 5');
    expect(await cachedRequest(cache, 'x', load)).toBe('');
    expect(await cachedRequest(cache, 'x', load)).toBe('x = 5');
    expect(load).toHaveBeenCalledTimes(2);
  });
});
//=============================================================================
