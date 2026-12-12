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
import { FigureAxesToolbar } from '../../src/panels/FigureAxesToolbar';
import {
  axesToolbarButtons,
  axesToolbarInside,
  axesToolbarPress,
  axesToolbarPressed,
} from '../../src/panels/axesToolbarModel';
import type { FigureTool } from '../../src/rpc/figureTypes';
import type { AxesToolbarEntry, RotatableAxes } from '../../src/rpc/types';
//=============================================================================
const axes2d: RotatableAxes = { handle: 7, rect: [0.1, 0.1, 0.8, 0.8], view: [0, 90] };
const axes3d: RotatableAxes = { ...axes2d, handle: 8, is3d: true, view: [-37.5, 30] };
//=============================================================================
afterEach(() => {
  vi.useRealTimers();
  vi.unstubAllGlobals();
  document.body.innerHTML = '';
});
//=============================================================================
const names = (axis: RotatableAxes) =>
  axesToolbarButtons(axis).map((item) => item.builtin ?? item.entry?.handle);
const entry = (handle: number, more: Partial<AxesToolbarEntry> = {}): AxesToolbarEntry => ({
  handle,
  kind: 'push',
  tooltip: '',
  ...more,
});
//=============================================================================
it('lists the default buttons, rotation only in 3D, and the toolbar buttons in order', () => {
  expect(names(axes2d)).toEqual([
    'export',
    'brush',
    'datacursor',
    'pan',
    'zoomin',
    'zoomout',
    'restoreview',
  ]);
  expect(names(axes3d)).toContain('rotate');
  expect(names({ ...axes2d, toolbar: 'default' })).toHaveLength(7);
  expect(axesToolbarButtons({ ...axes2d, toolbar: false })).toEqual([]);
  // the buttons of a toolbar: a mode axtoolbar made keeps it, a button of the user runs
  // its callback; rotation still only in 3D
  const toolbar = [
    entry(1, { kind: 'state', builtin: 'pan', iconName: 'pan' }),
    entry(2, { kind: 'state', builtin: 'rotate' }),
    entry(3, { kind: 'state', value: true }),
  ];
  expect(names({ ...axes2d, toolbar })).toEqual(['pan', 3]);
  expect(names({ ...axes3d, toolbar })).toEqual(['pan', 'rotate', 3]);
  expect(axesToolbarButtons({ ...axes2d, toolbar: [] })).toEqual([]);
});
//=============================================================================
//=============================================================================
it('goes inside the corner when the axes touches the top of the figure', () => {
  expect(axesToolbarInside(axes2d, 420)).toBe(false);
  expect(axesToolbarInside({ ...axes2d, rect: [0, 0.02, 1, 0.9] }, 420)).toBe(true);
});
//=============================================================================
it('maps a press to a mode or to an engine request', () => {
  expect(axesToolbarPress('pan', 7, 'inspect')).toEqual({ tool: 'pan' });
  expect(axesToolbarPress('pan', 7, 'pan')).toEqual({ tool: 'inspect' });
  // zoom out is the zoom mode turned outward
  expect(axesToolbarPress('zoomout', 7, 'inspect')).toEqual({
    request: { action: 'mode', mode: 'zoomout' },
  });
  expect(axesToolbarPress('zoomout', 7, 'zoom', true)).toEqual({ tool: 'inspect' });
  expect(axesToolbarPress('zoomin', 7, 'zoom', true)).toEqual({ tool: 'zoom' });
  expect(axesToolbarPressed('zoomout', 'zoom', true)).toBe(true);
  expect(axesToolbarPressed('zoomin', 'zoom', true)).toBe(false);
  expect(axesToolbarPressed('zoomin', 'zoom', false)).toBe(true);
  expect(axesToolbarPressed('restoreview', 'zoom', false)).toBeUndefined();
  expect(axesToolbarPress('restoreview', 7, 'zoom')).toEqual({
    request: { action: 'restore', axesHandle: 7 },
  });
  expect(axesToolbarPress('export', 7, 'inspect')).toBeNull();
});
//=============================================================================
it('renders over the hovered axes, marks the mode and routes the buttons', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.useFakeTimers();
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  const setTool = vi.fn();
  const action = vi.fn();
  const selectAxes = vi.fn();
  const exportFigure = vi.fn();
  const render = (hovered: number | null, tool: FigureTool) =>
    act(() =>
      root.render(
        <FigureAxesToolbar
          axes={[axes2d, axes3d]}
          hovered={hovered}
          tool={tool}
          zoomOut={false}
          setTool={setTool}
          selectAxes={selectAxes}
          action={action}
          buttonClick={() => undefined}
          buttonSelect={() => undefined}
          buttonSelect={() => undefined}
          figureHeight={420}
          exportFigure={exportFigure}
          saveAs={() => undefined}
          saveAsLabel="Save as…"
        />
      )
    );
  render(8, 'inspect');
  const bars = host.querySelectorAll('[role="toolbar"]');
  expect(bars).toHaveLength(1);
  expect((bars[0] as HTMLElement).dataset.axesHandle).toBe('8');
  const button = (name: string) =>
    host.querySelector(`[data-button="${name}"]`) as HTMLButtonElement;
  expect(button('rotate')).not.toBeNull();
  expect(button('datacursor').getAttribute('aria-pressed')).toBe('true');
  act(() => button('pan').click());
  expect(selectAxes).toHaveBeenCalledWith(8);
  expect(setTool).toHaveBeenCalledWith('pan');
  act(() => button('zoomout').click());
  expect(action).toHaveBeenCalledWith({ action: 'mode', mode: 'zoomout' });
  act(() => button('export').click());
  const items = [...host.querySelectorAll('[role="menuitem"]')] as HTMLButtonElement[];
  expect(items.map((item) => item.textContent)).toEqual([
    'Save as…',
    'Save PNG…',
    'Save SVG…',
    'Save PDF…',
  ]);
  act(() => items[2].click());
  expect(exportFigure).toHaveBeenCalledWith('svg');
  // shown with its mode pressed while the pointer is on the axes, without rotation in 2D
  render(7, 'pan');
  const shown = host.querySelector('[data-axes-handle="7"]') as HTMLElement;
  expect(shown).not.toBeNull();
  expect(shown.querySelector('[data-button="rotate"]')).toBeNull();
  expect(
    (shown.querySelector('[data-button="pan"]') as HTMLElement).getAttribute('aria-pressed')
  ).toBe('true');
  // the pointer gone, it lingers a moment, then hides even with a mode on
  render(null, 'pan');
  expect(host.querySelector('[role="toolbar"]')).not.toBeNull();
  act(() => vi.advanceTimersByTime(800));
  expect(host.querySelector('[role="toolbar"]')).toBeNull();
  // the pointer on the toolbar keeps it
  render(7, 'pan');
  const bar = host.querySelector('[role="toolbar"]') as HTMLElement;
  act(() => bar.dispatchEvent(new MouseEvent('mouseover', { bubbles: true })));
  render(null, 'pan');
  act(() => vi.advanceTimersByTime(800));
  expect(host.querySelector('[role="toolbar"]')).not.toBeNull();
  act(() => root.unmount());
});
//=============================================================================
it('draws the buttons of the user and sends their clicks to the engine', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  const setTool = vi.fn();
  const buttonClick = vi.fn();
  const buttonSelect = vi.fn();
  const axis: RotatableAxes = {
    ...axes2d,
    toolbar: [
      entry(11, { kind: 'state', value: true, tooltip: 'Mine', iconName: 'brush' }),
      entry(12, { tooltip: 'Run', iconUrl: 'data:image/png;base64,AA==' }),
      entry(13, {
        kind: 'state',
        builtin: 'pan',
        tooltip: 'Pan',
        iconName: 'pan',
        selection: true,
      }),
    ],
  };
  act(() =>
    root.render(
      <FigureAxesToolbar
        axes={[axis]}
        hovered={7}
        tool="inspect"
        zoomOut={false}
        setTool={setTool}
        selectAxes={() => undefined}
        action={() => undefined}
        buttonClick={buttonClick}
        buttonSelect={buttonSelect}
        figureHeight={420}
        exportFigure={() => undefined}
        saveAs={() => undefined}
        saveAsLabel="Save as…"
      />
    )
  );
  const buttons = [...host.querySelectorAll('.figure-axes-toolbar__button')] as HTMLButtonElement[];
  expect(buttons.map((button) => button.title)).toEqual([
    'Mine',
    'Run',
    'Pan (P): drag to move the view inside the axes; keep the subplot in place',
  ]);
  expect(buttons[0].getAttribute('aria-pressed')).toBe('true');
  expect(buttons[0].querySelector('.desktop-icon')).not.toBeNull();
  expect(buttons[1].getAttribute('aria-pressed')).toBeNull();
  expect(buttons[1].querySelector('img')?.getAttribute('src')).toBe('data:image/png;base64,AA==');
  act(() => buttons[0].click());
  expect(buttonClick).toHaveBeenCalledWith(11);
  // a mode of axtoolbar with no callback of the user runs in the page
  act(() => buttons[2].click());
  expect(setTool).toHaveBeenCalledWith('pan');
  expect(buttonClick).toHaveBeenCalledTimes(1);
  // with a SelectionChangedFcn, the engine still hears of the click
  expect(buttonSelect).toHaveBeenCalledWith(13);
  act(() => root.unmount());
});
//=============================================================================
it('greys the button of a mode the axes does not allow', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  const render = (modeAllowed: boolean | undefined) =>
    act(() =>
      root.render(
        <FigureAxesToolbar
          axes={[{ ...axes2d, modeAllowed }]}
          hovered={7}
          tool="pan"
          zoomOut={false}
          setTool={() => undefined}
          selectAxes={() => undefined}
          action={() => undefined}
          buttonClick={() => undefined}
          buttonSelect={() => undefined}
          buttonSelect={() => undefined}
          figureHeight={420}
          exportFigure={() => undefined}
          saveAs={() => undefined}
          saveAsLabel="Save as…"
        />
      )
    );
  render(false);
  const pan = () => host.querySelector('[data-button="pan"]') as HTMLButtonElement;
  expect(pan().getAttribute('aria-disabled')).toBe('true');
  expect(host.querySelector('[data-button="zoomin"]')!.getAttribute('aria-disabled')).toBeNull();
  render(undefined);
  expect(pan().getAttribute('aria-disabled')).toBeNull();
  act(() => root.unmount());
});
//=============================================================================
