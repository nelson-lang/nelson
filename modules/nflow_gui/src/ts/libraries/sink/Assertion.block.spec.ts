//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Assertion: the palette entry, the code generation support shown by the editor
// and the inspector (fields from the paramSpecs of the manifest).
//=============================================================================
import manifest from '../../../../../nflow_blocks/libraries/sink/library.json';
import { getBlockCapabilities } from '../../blocks/block-capabilities.js';
import { GENERATED_PANELS } from '../../blocks/renderers/generated.js';
//=============================================================================
test('Assertion is in the sink library, with C/Rust support', () => {
  const entry = (manifest as any).blocks.find((b: any) => b.type === 'Assertion');
  expect(entry).toBeDefined();
  expect(entry.icon).toBe('Assertion.svg');
  expect(entry.inputs).toHaveLength(1);
  expect(entry.outputs).toHaveLength(0);
  expect(entry.defaultParams).toEqual({ Enabled: true, StopWhenAssertionFail: true });
  expect(entry.paramSpecs.Enabled.kind).toBe('boolean');
  expect(entry.paramSpecs.StopWhenAssertionFail.kind).toBe('boolean');
  const caps = getBlockCapabilities({ type: 'Assertion' });
  expect(caps.c).toBe('supported');
  expect(caps.rust).toBe('supported');
  expect(GENERATED_PANELS['Assertion']).toBeUndefined();
});
//=============================================================================
