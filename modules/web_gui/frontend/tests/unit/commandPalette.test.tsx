//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({ run: vi.fn() }));
//=============================================================================
vi.mock('../../src/desktop/actions', () => ({
  desktopActions: () => [
    { id: 'file.open', title: 'Open File', category: 'File', run: mocks.run },
    { id: 'view.toolbar', title: 'Toggle Toolbar', category: 'View', run: vi.fn(), enabled: false },
  ],
}));
vi.mock('../../src/i18n', () => ({ t: (text: string) => text }));
import {
  CommandPalette,
  commandMatchScore,
  OPEN_PALETTE_EVENT,
} from '../../src/components/CommandPalette';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  for (let i = 0; i < 4; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
    callback(performance.now());
    return 1;
  });
  vi.stubGlobal('cancelAnimationFrame', vi.fn());
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
//=============================================================================
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('CommandPalette', () => {
  it('ranks prefix matches ahead of contained matches', () => {
    expect(commandMatchScore('Open File File', 'open')).toBeGreaterThan(
      commandMatchScore('File Open File', 'open')
    );
    expect(commandMatchScore('Toggle Toolbar View', 'missing')).toBe(-1);
  });

  it('opens from its event, filters, and runs the selected enabled command', async () => {
    await act(async () => root.render(<CommandPalette />));
    act(() =>
      window.dispatchEvent(new CustomEvent(OPEN_PALETTE_EVENT, { detail: { query: 'open' } }))
    );
    await flush();

    const input = host.querySelector<HTMLInputElement>('.palette__input')!;
    expect(input.value).toBe('open');
    expect(host.textContent).toContain('Open File');
    act(() => input.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true })));
    expect(mocks.run).toHaveBeenCalledOnce();
    expect(host.querySelector('.palette')).toBeNull();
  });
});
//=============================================================================
