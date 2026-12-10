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
import { contextMenuPlace } from '../../src/panels/FigureMenuBar';
//=============================================================================
describe('contextMenuPlace', () => {
  it('opens at the pointer when the menu fits', () => {
    expect(contextMenuPlace(100, 100, 150, 120, 1280, 720)).toEqual({ left: 100, top: 100 });
  });
  it('opens upwards near the bottom and to the left near the right', () => {
    expect(contextMenuPlace(100, 650, 150, 120, 1280, 720)).toEqual({ left: 100, top: 530 });
    expect(contextMenuPlace(1200, 100, 150, 120, 1280, 720)).toEqual({ left: 1050, top: 100 });
  });
  it('never leaves the window by the top or the left', () => {
    expect(contextMenuPlace(50, 60, 150, 120, 120, 100)).toEqual({ left: 0, top: 0 });
  });
});
//=============================================================================
