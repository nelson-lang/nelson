//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// TappedDelayLine: the palette entry, the code generation support shown by the editor
// and the inspector (fields from the paramSpecs of the manifest).
//=============================================================================
import manifest from '../../../../../nflow_blocks/libraries/discrete/library.json';
import { getBlockCapabilities } from '../../blocks/block-capabilities.js';
import { GENERATED_PANELS } from '../../blocks/renderers/generated.js';
//=============================================================================
test('TappedDelayLine is in the discrete library, with C/Rust support', () => {
  const entry = (manifest as any).blocks.find((b: any) => b.type === 'TappedDelayLine');
  expect(entry).toBeDefined();
  expect(entry.icon).toBe('TappedDelayLine.svg');
  expect(entry.inputs).toHaveLength(1);
  expect(entry.outputs).toHaveLength(1);
  expect(entry.defaultParams).toEqual({
    NumDelays: 4,
    vinit: 0,
    DelayOrder: 'Oldest',
    includeCurrent: false,
    samptime: -1,
  });
  expect(entry.paramSpecs.NumDelays.kind).toBe('expression');
  expect(entry.paramSpecs.vinit.kind).toBe('expression');
  expect(entry.paramSpecs.DelayOrder.kind).toBe('enum');
  expect(entry.paramSpecs.includeCurrent.kind).toBe('boolean');
  expect(entry.paramSpecs.samptime.kind).toBe('expression');
  const caps = getBlockCapabilities({ type: 'TappedDelayLine' });
  expect(caps.c).toBe('supported');
  expect(caps.rust).toBe('supported');
  expect(GENERATED_PANELS['TappedDelayLine']).toBeUndefined();
});
//=============================================================================
