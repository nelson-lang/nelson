//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// RateLimiterDynamic: the palette entry, the code generation support shown by the editor
// and the inspector (a static panel).
//=============================================================================
import manifest from '../../../../../nflow_blocks/libraries/nonlinear/library.json';
import { getBlockCapabilities } from '../../blocks/block-capabilities.js';
import { GENERATED_PANELS } from '../../blocks/renderers/generated.js';
//=============================================================================
test('RateLimiterDynamic is in the nonlinear library, with C/Rust support', () => {
  const entry = (manifest as any).blocks.find((b: any) => b.type === 'RateLimiterDynamic');
  expect(entry).toBeDefined();
  expect(entry.icon).toBe('RateLimiterDynamic.svg');
  expect(entry.inputs).toHaveLength(3);
  expect(entry.outputs).toHaveLength(1);
  expect(entry.defaultParams).toEqual({});
  expect(Object.keys(entry.paramSpecs)).toEqual([]);
  const caps = getBlockCapabilities({ type: 'RateLimiterDynamic' });
  expect(caps.c).toBe('supported');
  expect(caps.rust).toBe('supported');
  expect(GENERATED_PANELS['RateLimiterDynamic'].fields).toEqual([]);
});
//=============================================================================
