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
import type { Root } from 'react-dom/client';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { FigureInsertGallery } from '../../src/panels/FigureInsertGallery';
import { FigureAnnotationPlacer, FigureTextEditor } from '../../src/panels/FigureInsertOverlay';
import {
  annotationPoints,
  insertGallerySections,
  textEditorKey,
} from '../../src/panels/insertGalleryModel';
import type { InsertState } from '../../src/panels/insertGalleryModel';
//=============================================================================
const cartesian: InsertState = {
  kind: 'cartesian',
  is3d: false,
  title: true,
  subtitle: false,
  xlabel: false,
  ylabel: false,
  zlabel: false,
  legend: true,
  colorbar: false,
  grid: false,
  xgrid: true,
  ygrid: false,
  zgrid: false,
  rgrid: false,
  thetagrid: false,
  light: false,
};
//=============================================================================
let host: HTMLDivElement;
let root: Root;
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
afterEach(() => {
  act(() => root.unmount());
  vi.unstubAllGlobals();
  document.body.innerHTML = '';
});
//=============================================================================
const ids = (state: InsertState | null) =>
  insertGallerySections(state).map((section) => [
    section.id,
    section.items.map((item) => item.id).join(' '),
  ]);
//=============================================================================
it('offers what suits the selected axes', () => {
  expect(ids(cartesian)).toEqual([
    ['labels', 'title subtitle xlabel ylabel'],
    ['legends', 'legend colorbar'],
    ['grids', 'grid xgrid ygrid'],
    ['annotations', 'textarrow arrow doublearrow line textbox rectangle ellipse'],
  ]);
  expect(ids({ ...cartesian, is3d: true })).toEqual([
    ['labels', 'title subtitle xlabel ylabel zlabel'],
    ['legends', 'legend colorbar'],
    ['grids', 'grid xgrid ygrid zgrid'],
    ['annotations', 'textarrow arrow doublearrow line textbox rectangle ellipse'],
    ['lighting', 'light'],
  ]);
  expect(ids({ ...cartesian, kind: 'polar' })).toEqual([
    ['labels', 'title subtitle'],
    ['legends', 'legend colorbar'],
    ['grids', 'grid rgrid thetagrid'],
    ['annotations', 'textarrow arrow doublearrow line textbox rectangle ellipse'],
  ]);
  // without axes, annotations only
  expect(ids(null)).toEqual([
    ['annotations', 'textarrow arrow doublearrow line textbox rectangle ellipse'],
  ]);
  const legends = insertGallerySections(cartesian)[1].items;
  expect(legends.map((item) => item.on)).toEqual([true, false]);
});
//=============================================================================
it('turns dragged client points into figure fractions from the bottom left', () => {
  const stage = { left: 100, top: 50, width: 400, height: 200 };
  expect(annotationPoints(stage, { x: 180, y: 90 }, { x: 260, y: 110 })).toEqual({
    x: [0.2, 0.4],
    y: [0.8, 0.7],
  });
  // outside the figure stays on its edge
  expect(annotationPoints(stage, { x: 0, y: 0 }, { x: 900, y: 900 })).toEqual({
    x: [0, 1],
    y: [1, 0],
  });
});
//=============================================================================
it('reads the editor keys', () => {
  expect(textEditorKey('Enter', false)).toBe('commit');
  expect(textEditorKey('Enter', true)).toBeNull();
  expect(textEditorKey('Escape', false)).toBe('cancel');
  expect(textEditorKey('a', false)).toBeNull();
});
//=============================================================================
it('shows the state, keeps open on a toggle and closes on a label or an annotation', async () => {
  let state = cartesian;
  const loadState = vi.fn(() => Promise.resolve(state));
  const insert = vi.fn((item: string) => {
    if (item === 'colorbar') state = { ...state, colorbar: true };
    return Promise.resolve();
  });
  const annotate = vi.fn();
  const close = vi.fn();
  await act(async () => {
    root.render(
      <FigureInsertGallery
        loadState={loadState}
        insert={insert}
        annotate={annotate}
        close={close}
      />
    );
  });
  const button = (id: string) =>
    host.querySelector(`[data-item="${id}"]`) as HTMLButtonElement | null;
  expect(button('legend')?.getAttribute('aria-pressed')).toBe('true');
  expect(button('colorbar')?.getAttribute('aria-pressed')).toBe('false');
  expect(button('title')?.querySelector('.figure-insert-present')).not.toBeNull();
  expect(button('zlabel')).toBeNull();
  expect(button('light')).toBeNull();
  await act(async () => button('colorbar')?.click());
  expect(insert).toHaveBeenCalledWith('colorbar');
  expect(close).not.toHaveBeenCalled();
  expect(loadState).toHaveBeenCalledTimes(2);
  expect(button('colorbar')?.getAttribute('aria-pressed')).toBe('true');
  await act(async () => button('xlabel')?.click());
  expect(insert).toHaveBeenCalledWith('xlabel');
  expect(close).toHaveBeenCalledTimes(1);
  await act(async () => button('arrow')?.click());
  expect(annotate).toHaveBeenCalledWith('arrow');
  expect(close).toHaveBeenCalledTimes(2);
  // the state is read once per opening, not on every render
  await act(async () => {
    root.render(
      <FigureInsertGallery
        loadState={loadState}
        insert={insert}
        annotate={annotate}
        close={close}
      />
    );
  });
  expect(loadState).toHaveBeenCalledTimes(2);
});
//=============================================================================
it('draws an annotation with a preview and gives it up on Escape', () => {
  const place = vi.fn();
  const cancel = vi.fn();
  act(() => root.render(<FigureAnnotationPlacer item="rectangle" place={place} cancel={cancel} />));
  const placer = host.querySelector('.figure-annotation-placer') as HTMLDivElement;
  placer.getBoundingClientRect = () =>
    ({ left: 0, top: 0, width: 400, height: 200, right: 400, bottom: 200 } as DOMRect);
  const mouse = (type: string, x: number, y: number) =>
    placer.dispatchEvent(
      new MouseEvent(type, { bubbles: true, clientX: x, clientY: y, button: 0 })
    );
  act(() => mouse('mousedown', 40, 40));
  act(() => mouse('mousemove', 120, 80));
  expect(host.querySelector('.figure-annotation-preview rect')?.getAttribute('width')).toBe('80');
  act(() => mouse('mouseup', 120, 80));
  expect(place).toHaveBeenCalledWith({ x: [0.1, 0.3], y: [0.8, 0.6] });
  expect(host.querySelector('.figure-annotation-preview')).toBeNull();
  act(() => window.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape' })));
  expect(cancel).toHaveBeenCalled();
});
//=============================================================================
it('edits a text in place: Enter keeps a change, Escape gives it up', () => {
  const commit = vi.fn();
  const cancel = vi.fn();
  const edit = { handle: 5, text: 'Title', box: [0.4, 0.9, 0.1, 0.05], fontSize: 11, group: 'g' };
  const render = () =>
    act(() =>
      root.render(
        <FigureTextEditor
          edit={edit as typeof edit & { box: [number, number, number, number] }}
          commit={commit}
          cancel={cancel}
        />
      )
    );
  render();
  const area = host.querySelector('textarea') as HTMLTextAreaElement;
  expect(document.activeElement).toBe(area);
  expect(area.style.left).toBe('40%');
  expect(area.style.bottom).toBe('90%');
  const type = (value: string) => {
    const setter = Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')?.set;
    setter?.call(area, value);
    area.dispatchEvent(new Event('input', { bubbles: true }));
  };
  act(() => type('Growth'));
  act(() => {
    area.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }));
  });
  expect(commit).toHaveBeenCalledWith('Growth');
  act(() => root.unmount());
  root = createRoot(host);
  render();
  const again = host.querySelector('textarea') as HTMLTextAreaElement;
  act(() => {
    again.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', bubbles: true }));
  });
  expect(cancel).toHaveBeenCalledTimes(1);
  expect(commit).toHaveBeenCalledTimes(1);
});
//=============================================================================
