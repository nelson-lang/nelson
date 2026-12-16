//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({ destroy: vi.fn() }));
//=============================================================================
vi.mock('../../src/panels/FigurePanel', () => ({ FigurePanel: () => <div>Figure</div> }));
vi.mock('react-dom/client', () => ({
  default: {
    createRoot: () => ({ render: vi.fn(), unmount: mocks.destroy }),
  },
}));
import { mountLiveFigure } from '../../src/replayer/notebookFigureLive';
//=============================================================================
beforeEach(() => {
  vi.stubGlobal(
    'matchMedia',
    vi.fn(() => ({ matches: true }))
  );
});
afterEach(() => {
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('mountLiveFigure', () => {
  it('mounts a styled inline figure and removes it when destroyed', () => {
    const container = document.createElement('div');
    const figure = mountLiveFigure(container, 4, 'Figure 5');
    expect(container.firstElementChild?.className).toContain('nelson-shell--light');
    expect(container.firstElementChild?.className).toContain('nls-figure-live');
    figure.destroy();
    expect(mocks.destroy).toHaveBeenCalledOnce();
    expect(container.childElementCount).toBe(0);
  });
});
//=============================================================================
