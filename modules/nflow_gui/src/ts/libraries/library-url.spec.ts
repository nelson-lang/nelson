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
import { libraryFileUrl, librariesRootUrl } from './library-url.js';
//=============================================================================
describe('library file URLs', () => {
  const logicIcon = 'http://host/nflow/libraries/logic/exports/Logic.svg';

  it('resolves from a library render module bundle', () => {
    expect(
      libraryFileUrl('http://host/nflow/libraries/logic/blocks.js', 'logic', 'exports/Logic.svg')
    ).toBe(logicIcon);
  });

  it('resolves from the application bundles', () => {
    expect(libraryFileUrl('http://host/nflow/app/app-x1.js', 'logic', 'exports/Logic.svg')).toBe(
      logicIcon
    );
    expect(
      libraryFileUrl(
        'http://host/nflow/app/chunks/quick-insert-x2.js',
        'logic',
        'exports/Logic.svg'
      )
    ).toBe(logicIcon);
  });

  it('resolves from the dev server sources', () => {
    expect(
      librariesRootUrl('http://localhost:5173/src/ts/libraries/generic-block-renderer.ts')
    ).toBe('http://localhost:5173/src/ts/libraries/');
    expect(
      libraryFileUrl(
        'http://localhost:5173/src/ts/libraries/utility/Mux.ts?t=1',
        'utility',
        'exports/Mux.svg'
      )
    ).toBe('http://localhost:5173/src/ts/libraries/utility/exports/Mux.svg');
  });

  it('never doubles the libraries folder', () => {
    for (const moduleUrl of [
      'http://host/libraries/discrete/blocks.js',
      'http://host/app/library-loader.js',
      'http://host/app/chunks/c.js',
    ]) {
      expect(libraryFileUrl(moduleUrl, 'discrete', 'Delay.svg')).toBe(
        'http://host/libraries/discrete/Delay.svg'
      );
    }
  });
});
//=============================================================================
