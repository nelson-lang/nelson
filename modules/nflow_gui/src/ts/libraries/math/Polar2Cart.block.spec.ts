//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Polar2Cart: the palette entry, the code generation support shown by the editor
// and the inspector (a static panel).
//=============================================================================
import manifest from '../../../../../nflow_blocks/libraries/math/library.json';
import { getBlockCapabilities } from '../../blocks/block-capabilities.js';
import { GENERATED_PANELS } from '../../blocks/renderers/generated.js';
//=============================================================================
test('Polar2Cart is in the math library, with C/Rust support', () => {
  const entry = (manifest as any).blocks.find((b: any) => b.type === 'Polar2Cart');
  expect(entry).toBeDefined();
  expect(entry.icon).toBe('Polar2Cart.svg');
  expect(entry.inputs).toHaveLength(2);
  expect(entry.outputs).toHaveLength(2);
  expect(entry.defaultParams).toEqual({});
  expect(Object.keys(entry.paramSpecs)).toEqual([]);
  const caps = getBlockCapabilities({ type: 'Polar2Cart' });
  expect(caps.c).toBe('supported');
  expect(caps.rust).toBe('supported');
  expect(GENERATED_PANELS['Polar2Cart'].fields).toEqual([]);
});
//=============================================================================
