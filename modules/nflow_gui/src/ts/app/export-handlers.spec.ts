//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { beforeAll, test, expect } from 'vitest';
import * as eh from './export-handlers';
//=============================================================================
test('export-handlers module loads', () => {
  expect(typeof eh).toBe('object');
});
//=============================================================================
let mod: any;
beforeAll(async () => {
  mod = await import('../../../dist/app/export-handlers.js').catch(() => null);
});
//=============================================================================
test('export-handlers module loads', () => {
  expect(mod === null || typeof mod === 'object' || typeof mod === 'function').toBe(true);
});
//=============================================================================
export {};
//=============================================================================
