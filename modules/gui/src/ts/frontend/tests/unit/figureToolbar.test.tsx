//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act, useState } from 'react';
import { createRoot } from 'react-dom/client';
import { expect, it, vi } from 'vitest';
import { FigureToolbar } from '../../src/panels/FigureToolbar';
//=============================================================================
it('shows the view tools without the modes, which are on each axes, and routes actions', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  const noop = () => undefined;
  const onAction = vi.fn();
  const copyFigure = vi.fn();
  function Workspace({ saveAsLabel }: { saveAsLabel?: string }) {
    const [details, setDetails] = useState(false);
    return (
      <FigureToolbar
        is3d
        detailsVisible={details}
        toggleDetails={() => setDetails(!details)}
        inspectorOpen={false}
        toggleInspector={noop}
        maximized={false}
        onAction={onAction}
        exportFigure={noop}
        exporting={false}
        saveAs={noop}
        saveAsLabel={saveAsLabel}
        print={noop}
        copyFigure={copyFigure}
        refresh={noop}
        detach={noop}
        detachLabel="Undock"
      />
    );
  }
  const button = (name: string) =>
    [...host.querySelectorAll('button')].find(
      (element) => (element.getAttribute('aria-label') ?? element.textContent?.trim()) === name
    );
  const click = (name: string) => {
    const element = button(name);
    expect(element, name).toBeDefined();
    act(() => element!.click());
  };
  const openMore = () => {
    const more = button('More figure actions');
    expect(more).toBeDefined();
    if (more!.getAttribute('aria-expanded') !== 'true') act(() => more!.click());
  };
  const openExport = () => {
    const exportButton = host.querySelector<HTMLButtonElement>('.figure-export-primary');
    expect(exportButton).not.toBeNull();
    if (exportButton!.getAttribute('aria-expanded') !== 'true') act(() => exportButton!.click());
  };
  try {
    act(() => root.render(<Workspace />));
    const nav = host.querySelector('[aria-label="Figure navigation"]');
    expect(nav).not.toBeNull();
    expect(nav?.textContent).toContain('Fit');
    expect(nav?.textContent).toContain('Restore view');
    // the modes are on the toolbar of each axes
    for (const mode of ['Inspect', 'Zoom', 'Pan', 'Brush', 'Rotate'])
      expect(button(mode), mode).toBeUndefined();
    expect(button('Fit')?.title).toContain('keep the current orientation');

    click('Fit');
    expect(onAction).toHaveBeenLastCalledWith({ action: 'fit' });
    click('Restore view');
    expect(onAction).toHaveBeenLastCalledWith({ action: 'restore' });

    openMore();
    click('Zoom in');
    expect(onAction).toHaveBeenLastCalledWith({ action: 'zoom', factor: 1.25 });
    openMore();
    click('Zoom out');
    expect(onAction).toHaveBeenLastCalledWith({ action: 'zoom', factor: 0.8 });
    openMore();
    click('Copy figure');
    expect(copyFigure).toHaveBeenCalledTimes(1);
    openMore();
    click('Use current view as reference');
    expect(onAction).toHaveBeenLastCalledWith({ action: 'reference' });
    openMore();
    click('Plot details bar');
    openMore();
    expect(button('Plot details bar')?.getAttribute('aria-pressed')).toBe('true');

    expect(host.textContent).toContain('Properties');
    expect(host.textContent).toContain('Export');
    expect(host.querySelector('.figure-export-primary')?.getAttribute('title')).toContain(
      'download'
    );
    // saving and exporting share the Export menu
    openMore();
    expect(button('Save as…')).toBeUndefined();
    openExport();
    expect(button('Save as…')?.title).toContain('local file');
    expect(host.querySelector('[aria-label="Export figure"]')?.textContent).toContain('Save as…');
    act(() => root.render(<Workspace saveAsLabel="Save to workspace…" />));
    openExport();
    expect(button('Save to workspace…')?.title).toContain('virtual filesystem');
  } finally {
    act(() => root.unmount());
    host.remove();
    vi.unstubAllGlobals();
  }
});
//=============================================================================
it('hides the navigation tools and the details bar toggle when the figure ToolBar is none', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  const noop = () => undefined;
  const render = (toolbarHidden: boolean) =>
    act(() =>
      root.render(
        <FigureToolbar
          is3d={false}
          detailsVisible
          toggleDetails={noop}
          toolbarHidden={toolbarHidden}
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
  const buttons = () => [...host.querySelectorAll('button')];
  render(true);
  expect(host.querySelector('[aria-label="Figure navigation"]')).toBeNull();
  act(() =>
    buttons()
      .find((b) => b.getAttribute('aria-label') === 'More figure actions')!
      .click()
  );
  expect(buttons().some((b) => b.textContent?.trim() === 'Plot details bar')).toBe(false);
  render(false);
  expect(host.querySelector('[aria-label="Figure navigation"]')).not.toBeNull();
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
});
//=============================================================================
it('draws no tool row in a figure window whose toolbar is hidden', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  const noop = () => undefined;
  const render = (rowHidden: boolean) =>
    act(() =>
      root.render(
        <FigureToolbar
          is3d={false}
          detailsVisible={false}
          toggleDetails={noop}
          toolbarHidden
          rowHidden={rowHidden}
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
          detachLabel="Dock"
        />
      )
    );
  // a docked figure keeps the actions of its panel
  render(false);
  expect(host.querySelector('.figure-workspace-header')).not.toBeNull();
  render(true);
  expect(host.querySelector('.figure-workspace-header')).toBeNull();
  expect(host.querySelectorAll('button')).toHaveLength(0);
  // the row comes back with the toolbar
  render(false);
  expect(host.querySelector('.figure-workspace-header')).not.toBeNull();
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
});
//=============================================================================
it('keeps an open menu above the bottom of a small figure panel', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  // the panel ends at panelBottom, the menu starts 50 pixels down the window
  let panelBottom = 260;
  const box = (top: number, bottom: number) =>
    ({
      top,
      bottom,
      left: 0,
      right: 420,
      width: 420,
      height: bottom - top,
      x: 0,
      y: top,
    } as DOMRect);
  const rects = vi
    .spyOn(HTMLElement.prototype, 'getBoundingClientRect')
    .mockImplementation(function (this: HTMLElement) {
      if (this.classList.contains('figure-panel')) return box(0, panelBottom);
      if (this.classList.contains('figure-workspace-menu')) return box(50, 400);
      return box(0, 0);
    });
  const host = document.createElement('div');
  host.className = 'figure-panel';
  document.body.appendChild(host);
  const root = createRoot(host);
  const noop = () => undefined;
  try {
    act(() =>
      root.render(
        <FigureToolbar
          is3d={false}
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
    const header = host.querySelector<HTMLElement>('.figure-workspace-header')!;
    act(() => host.querySelector<HTMLButtonElement>('.figure-export-primary')!.click());
    expect(host.querySelector('[aria-label="Export figure"]')).not.toBeNull();
    // 260 - 50 - 8
    expect(header.style.getPropertyValue('--figure-menu-room')).toBe('202px');
    // the padding and border of the menu come off its max-height
    act(() => host.querySelector<HTMLButtonElement>('.figure-export-primary')!.click());
    const style = document.createElement('style');
    style.textContent = '.figure-workspace-menu { padding: 14px; border: 1px solid; }';
    document.head.appendChild(style);
    act(() => host.querySelector<HTMLButtonElement>('.figure-export-primary')!.click());
    expect(header.style.getPropertyValue('--figure-menu-room')).toBe('172px');
    style.remove();
    panelBottom = 100;
    act(() => window.dispatchEvent(new Event('resize')));
    // never below 80 pixels
    expect(header.style.getPropertyValue('--figure-menu-room')).toBe('80px');
  } finally {
    act(() => root.unmount());
    host.remove();
    rects.mockRestore();
    vi.unstubAllGlobals();
  }
});
//=============================================================================
