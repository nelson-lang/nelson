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
import { figureFileRoute, fileExtension } from '../../src/wasm/figurePicture';
//=============================================================================
describe('figureFileRoute', () => {
  it('leaves vector formats to the engine', () => {
    expect(figureFileRoute('/workspace/plot.svg')).toEqual({ by: 'engine' });
    expect(figureFileRoute('/workspace/plot.PDF')).toEqual({ by: 'engine' });
  });
  it('has the page write the formats a browser encodes', () => {
    expect(figureFileRoute('a/b.png')).toEqual({ by: 'page', type: 'image/png', convert: false });
    expect(figureFileRoute('a/b.JPEG')).toEqual({ by: 'page', type: 'image/jpeg', convert: false });
    expect(figureFileRoute('b.webp')).toEqual({ by: 'page', type: 'image/webp', convert: false });
  });
  it('goes through a PNG the engine converts for any other picture format', () => {
    expect(figureFileRoute('shot.bmp')).toEqual({ by: 'page', type: 'image/png', convert: true });
    expect(figureFileRoute('shot.tiff')).toEqual({ by: 'page', type: 'image/png', convert: true });
    expect(figureFileRoute('noextension')).toEqual({
      by: 'page',
      type: 'image/png',
      convert: false,
    });
  });
});
//=============================================================================
describe('fileExtension', () => {
  it('reads the extension of the file name only', () => {
    expect(fileExtension('/a.b/c')).toBe('');
    expect(fileExtension('/a.b/c.PNG')).toBe('png');
    expect(fileExtension('.hidden')).toBe('');
  });
});
//=============================================================================
