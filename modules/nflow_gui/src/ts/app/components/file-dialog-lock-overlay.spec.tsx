//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, describe, expect, it } from 'vitest';
import { createFileDialogLockOverlay } from './file-dialog-lock-overlay';
//=============================================================================
afterEach(() => {
  document.getElementById('nf-file-dialog-overlay-root')?.remove();
});
//=============================================================================
describe('createFileDialogLockOverlay', () => {
  it('adds an input-blocking overlay and toggles its visibility', () => {
    const controller = createFileDialogLockOverlay();
    const overlay = document.getElementById('nf-file-dialog-overlay')!;
    expect(overlay.style.display).toBe('none');
    expect(overlay.style.pointerEvents).toBe('auto');
    controller.show();
    expect(overlay.style.display).toBe('block');
    controller.hide();
    expect(overlay.style.display).toBe('none');
  });
});
//=============================================================================
