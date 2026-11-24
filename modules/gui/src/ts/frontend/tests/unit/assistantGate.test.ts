//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, it, expect } from 'vitest';
import {
  isAssistantUiEnabled,
  setDesktopCapabilities,
  subscribeDesktopCapabilities,
} from '../../src/desktop/capabilities';
//=============================================================================
describe('Assistant UI gate', () => {
  it('stays off unless the engine advertises the assistant', () => {
    setDesktopCapabilities({ nflow: true });
    expect(isAssistantUiEnabled()).toBe(false);
    setDesktopCapabilities({ nflow: true, assistant: true });
    expect(isAssistantUiEnabled()).toBe(true);
    setDesktopCapabilities({ nflow: true, assistant: false });
    expect(isAssistantUiEnabled()).toBe(false);
  });

  it('notifies subscribers so the toolbar buttons update', () => {
    let calls = 0;
    const off = subscribeDesktopCapabilities(() => calls++);
    setDesktopCapabilities({ nflow: true, assistant: true });
    off();
    setDesktopCapabilities({ nflow: true, assistant: false });
    expect(calls).toBe(1);
  });
});
//=============================================================================
