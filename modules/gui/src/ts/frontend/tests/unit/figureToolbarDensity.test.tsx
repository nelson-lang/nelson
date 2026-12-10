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
import { createRoot } from 'react-dom/client';
import { afterEach, expect, it, vi } from 'vitest';
import { FigureToolbar } from '../../src/panels/FigureToolbar';
import {
  fitToolbarDensity,
  MAX_TOOLBAR_DENSITY,
  toolbarDenseSteps,
} from '../../src/panels/figureToolbarDensity';
//=============================================================================
afterEach(() => {
  vi.unstubAllGlobals();
  document.body.innerHTML = '';
});
//=============================================================================
it('takes the first density at which the toolbar fits', () => {
  expect(fitToolbarDensity(() => false)).toBe(0);
  expect(fitToolbarDensity((density) => density < 2)).toBe(2);
  expect(fitToolbarDensity(() => true)).toBe(MAX_TOOLBAR_DENSITY);
  expect(toolbarDenseSteps(0)).toBe('');
  expect(toolbarDenseSteps(3)).toBe('d1 d2 d3');
});
//=============================================================================
it('gets denser as the window narrows and moves the view tools to the menu', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  // the row needs 900 px at density 0 and 100 px less at each step
  let available = 1200;
  let resize: ((width: number) => void) | null = null;
  vi.stubGlobal(
    'ResizeObserver',
    class {
      constructor(callback: (entries: { contentRect: { width: number } }[]) => void) {
        resize = (width) => callback([{ contentRect: { width } }]);
      }
      observe() {}
      disconnect() {}
    }
  );
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  const noop = () => undefined;
  act(() =>
    root.render(
      <FigureToolbar
        is3d
        view={[-37.5, 30]}
        detailsVisible={false}
        toggleDetails={noop}
        inspectorOpen={false}
        toggleInspector={noop}
        maximized={false}
        onAction={noop}
        exportFigure={noop}
        exporting={false}
        saveAs={noop}
        print={noop}
        copyFigure={noop}
        refresh={noop}
        detach={noop}
        detachLabel="Undock"
      />
    )
  );
  const header = host.querySelector('.figure-workspace-header') as HTMLElement;
  const row = host.querySelector('.figure-workspace-heading') as HTMLElement;
  Object.defineProperty(row, 'clientWidth', { get: () => available });
  Object.defineProperty(row, 'scrollWidth', {
    get: () => 900 - 100 * (header.dataset.dense?.split(' ').filter(Boolean).length ?? 0),
  });
  const widthTo = (width: number) => {
    available = width;
    act(() => resize!(width));
    return header.dataset.dense;
  };
  expect(widthTo(1200)).toBe('');
  expect(widthTo(800)).toBe('d1');
  expect(widthTo(620)).toBe('d1 d2 d3');
  expect(widthTo(350)).toBe('d1 d2 d3 d4 d5');
  // the densest toolbar keeps Fit, Restore view and the presets in the ••• menu
  act(() => (host.querySelector('[aria-label="More figure actions"]') as HTMLElement).click());
  const menu = host.querySelector('.figure-more-viewtools') as HTMLElement;
  expect(menu.querySelector('[aria-label="Fit"]')).not.toBeNull();
  expect(menu.querySelector('[aria-label="Restore view"]')).not.toBeNull();
  expect(menu.querySelector('select')).not.toBeNull();
  expect(host.querySelector('.figure-more-dense')?.textContent).toContain('Properties');
  // widening the window brings the labels back
  expect(widthTo(1200)).toBe('');
  act(() => root.unmount());
});
//=============================================================================
