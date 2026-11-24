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
import { CONTROL_TYPES, defaultBlockFor, schema } from '../../src/notebook/schema';
//=============================================================================
describe('Notebook block schema', () => {
  it('registers every control specification used by the insert menu', () => {
    for (const type of CONTROL_TYPES) {
      expect(schema.blockSchema).toHaveProperty(type);
      expect(defaultBlockFor(type).type).toBe(type);
    }
  });

  it('creates useful defaults for executable and presentational blocks', () => {
    expect(defaultBlockFor('codecell')).toEqual({ type: 'codecell', props: { code: 'y = 2 + 2' } });
    expect(defaultBlockFor('equation')).toEqual({ type: 'equation', props: { latex: 'E = mc^2' } });
    expect(defaultBlockFor('livetask')).toEqual({
      type: 'livetask',
      props: { op: 'plot', inputVar: '', outVar: 'result' },
    });
    expect(defaultBlockFor('unknown')).toEqual({ type: 'paragraph', content: '' });
  });
});
//=============================================================================
