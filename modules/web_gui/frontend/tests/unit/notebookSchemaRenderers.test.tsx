//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { isValidElement } from 'react';
import { describe, expect, it, vi } from 'vitest';
//=============================================================================
const renderers = vi.hoisted(
  (): Array<(props: { block: unknown; editor: unknown }) => unknown> => []
);

vi.mock('@blocknote/core', () => ({
  defaultBlockSpecs: {},
  BlockNoteSchema: {
    create: ({ blockSpecs }: { blockSpecs: Record<string, unknown> }) => ({
      blockSchema: {},
      blockSpecs,
    }),
  },
}));

vi.mock('@blocknote/react', () => ({
  createReactBlockSpec: (
    _config: unknown,
    implementation: { render: (props: { block: unknown; editor: unknown }) => unknown }
  ) => {
    renderers.push(implementation.render);
    return () => ({});
  },
}));
//=============================================================================
describe('Notebook schema render registrations', () => {
  it('registers executable React render callbacks for every custom block', async () => {
    await import('../../src/notebook/schema');

    expect(renderers).toHaveLength(15);
    for (const render of renderers) {
      expect(isValidElement(render({ block: {}, editor: {} }))).toBe(true);
    }
  }, 15_000);
});
//=============================================================================
