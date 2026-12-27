//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// shares one request per key; a failed one is forgotten and asked again next time
export function cachedRequest(
  cache: Map<string, Promise<string>>,
  key: string,
  load: () => Promise<string>
): Promise<string> {
  let pending = cache.get(key);
  if (!pending) {
    pending = load().catch(() => {
      cache.delete(key);
      return '';
    });
    cache.set(key, pending);
  }
  return pending;
}
//=============================================================================
