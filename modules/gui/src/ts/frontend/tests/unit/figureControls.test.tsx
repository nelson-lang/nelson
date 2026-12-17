//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act } from 'react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { createRoot, type Root } from 'react-dom/client';
import { FigureControls, sliderKeyValue } from '../../src/panels/FigureControls';
import type { UIControl } from '../../src/rpc/types';
//=============================================================================
// The icon pixels go through a canvas, which this environment does not draw.
vi.mock('../../src/panels/buttonIcon', () => ({
  buttonIconUrl: (icon?: unknown) => (icon ? 'data:image/png;base64,ICON' : null),
}));
//=============================================================================
const mounted: Array<{ root: Root; host: HTMLDivElement }> = [];
function control(overrides: Partial<UIControl> = {}): UIControl {
  return {
    handle: 1,
    style: 'pushbutton',
    text: 'Run calculation',
    x: 20,
    y: 30,
    w: 160,
    h: 28,
    value: 0.25,
    min: 0,
    max: 1,
    fontSize: 12,
    enabled: true,
    ...overrides,
  };
}
//=============================================================================
function renderControls(controls: UIControl[], onAction = vi.fn()) {
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  mounted.push({ root, host });
  const update = (next: UIControl[]) => {
    act(() => {
      root.render(<FigureControls controls={next} onAction={onAction} onMenuSelect={vi.fn()} />);
    });
  };
  update(controls);
  return { host, update, onAction };
}
//=============================================================================
beforeEach(() => vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true));
afterEach(() => {
  for (const { root, host } of mounted.splice(0)) {
    act(() => root.unmount());
    host.remove();
  }
  vi.unstubAllGlobals();
});
//=============================================================================
describe('FigureControls button icon', () => {
  it('shows the icon of a button over its background color, fitted in the button', () => {
    const { host } = renderControls([
      control({ background: 'rgb(245, 245, 245)', icon: { width: 2, height: 1, rgba: 'AA==' } }),
      control({ handle: 2, style: 'togglebutton', icon: { width: 2, height: 1, rgba: 'AA==' } }),
      control({ handle: 3 }),
    ]);
    const buttons = host.querySelectorAll('button');
    const withColor = buttons[0].getAttribute('style') ?? '';
    expect(withColor).toContain('url("data:image/png;base64,ICON")');
    expect(withColor).toContain('contain');
    expect(withColor).toContain('rgb(245, 245, 245)');
    expect(buttons[1].getAttribute('style')).toContain('url("data:image/png;base64,ICON")');
    expect(buttons[2].getAttribute('style')).not.toContain('url(');
  });
});
//=============================================================================
describe('FigureControls modern dials', () => {
  it('leaves container chrome on the canvas so its title and axes remain visible', () => {
    const { host } = renderControls([
      control({ style: 'panel', text: 'Line style', background: '#f5f5f5', foreground: '#fff' }),
      control({ handle: 2, style: 'radiobutton', text: 'Solid' }),
    ]);
    expect(host.querySelectorAll('.figure-uicontrol')).toHaveLength(1);
    expect(host.textContent).toBe('Solid');
  });

  it('anchors switch labels outside the track without moving the track', () => {
    const { host } = renderControls([
      control({ style: 'switch', w: 46, h: 22, items: ['Hidden', 'Visible'] }),
    ]);
    const face = host.querySelector('svg[role="button"]') as SVGElement | null;
    expect(face?.getAttribute('viewBox')).toBe('0 0 46 22');
    expect(face?.style.overflow).toBe('visible');
    const labels = Array.from(host.querySelectorAll('svg text'));
    expect(labels.map((label) => label.textContent)).toEqual(['Hidden', 'Visible']);
    expect(labels[0].getAttribute('x')).toBe('-7');
    expect(labels[1].getAttribute('x')).toBe('52');
  });

  it('renders vertical rocker switches with the shared SVG geometry', () => {
    const { host, onAction } = renderControls([
      control({
        style: 'switch',
        text: 'Power',
        w: 24,
        h: 46,
        items: ['Off', 'On'],
        data: { vertical: true },
      }),
    ]);
    const rocker = host.querySelector('svg[role="button"]') as SVGElement | null;
    expect(rocker).not.toBeNull();
    expect(rocker?.getAttribute('aria-label')).toBe('Off/On');
    expect(rocker?.querySelector('rect')).not.toBeNull();
    act(() => rocker?.dispatchEvent(new MouseEvent('click', { bubbles: true })));
    expect(onAction).toHaveBeenCalledWith(expect.objectContaining({ style: 'switch' }), 1, 'Power');
  });

  it('paints slider tick labels outside its thin track and retains keyboard actions', () => {
    const slider = control({
      style: 'slider',
      w: 225,
      h: 3,
      value: 1,
      min: 0.5,
      max: 6,
      data: { major: [1, 2, 3], labels: ['1', '2', '3'] },
    });
    const { host, onAction } = renderControls([slider]);
    expect(host.querySelector('svg')?.style.overflow).toBe('visible');
    expect(host.querySelectorAll('svg text')).toHaveLength(3);
    const input = host.querySelector('input')!;
    expect(input.getAttribute('aria-orientation')).toBe('horizontal');
    act(() => {
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(input, '2');
      input.dispatchEvent(new Event('input', { bubbles: true }));
      input.dispatchEvent(new Event('change', { bubbles: true }));
    });
    expect(onAction).toHaveBeenCalledWith(slider, 2, slider.text);
  });

  it('allows knob ticks to extend outside the authored face', () => {
    const { host } = renderControls([control({ style: 'knob', w: 70, h: 70 })]);
    const svg = host.querySelector('svg')!;
    expect(svg.style.overflow).toBe('visible');
    expect(svg.querySelector('circle')?.getAttribute('r')).toBe('34');
  });
});
//=============================================================================
describe('FigureControls pushbuttons', () => {
  it('renders the caption and authored control geometry', () => {
    const { host } = renderControls([control({ tooltip: 'Start the calculation' })]);
    const button = host.querySelector('button');
    expect(button).not.toBeNull();
    expect(button?.textContent).toBe('Run calculation');
    expect(button?.title).toBe('Start the calculation');
    expect(button?.style.left).toBe('20px');
    expect(button?.style.top).toBe('30px');
    expect(button?.style.width).toBe('160px');
    expect(button?.style.height).toBe('28px');
    expect(button?.disabled).toBe(false);
  });

  it('dispatches one click with the existing value and caption', () => {
    const push = control();
    const { host, onAction } = renderControls([push]);
    act(() => {
      host
        .querySelector('button')
        ?.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true }));
    });
    expect(onAction).toHaveBeenCalledExactlyOnceWith(push, 0.25, 'Run calculation');
    expect(push.value).toBe(0.25);
  });

  it('does not dispatch the activation callback on mouse-down', () => {
    const { host, onAction } = renderControls([control()]);
    act(() => {
      host.querySelector('button')?.dispatchEvent(new MouseEvent('mousedown', { bubbles: true }));
    });
    expect(onAction).not.toHaveBeenCalled();
  });

  it('keeps disabled controls visible without activating them', () => {
    const { host, onAction } = renderControls([control({ enabled: false })]);
    const button = host.querySelector('button');
    expect(button?.textContent).toBe('Run calculation');
    expect(button?.disabled).toBe(true);
    act(() => button?.click());
    expect(onAction).not.toHaveBeenCalled();
  });

  it('uses refreshed enabled state and caption for the next activation', () => {
    const { host, update, onAction } = renderControls([control({ enabled: false })]);
    const updated = control({ text: 'Recalculate' });
    update([updated]);
    expect(host.querySelector('button')?.disabled).toBe(false);
    act(() => {
      host
        .querySelector('button')
        ?.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true }));
    });
    expect(onAction).toHaveBeenCalledExactlyOnceWith(updated, 0.25, 'Recalculate');
  });

  it('shows immediate pending feedback until the backend refreshes the caption', () => {
    const { host, update } = renderControls([control({ text: 'Start' })]);
    const button = host.querySelector('button');
    act(() => {
      button?.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true }));
    });
    expect(button?.textContent).toBe('Start…');
    update([control({ text: 'Reset' })]);
    expect(host.querySelector('button')?.textContent).toBe('Reset');
  });

  it('leaves html controls to their iframe host while rendering adjacent pushbuttons', () => {
    const html = control({ handle: 2, style: 'html', text: 'HTML export label' });
    const { host, update } = renderControls([html]);
    expect(host.querySelector('.figure-uicontrol')).toBeNull();
    update([html, control()]);
    expect(host.querySelectorAll('.figure-uicontrol')).toHaveLength(1);
    expect(host.querySelector('button')?.textContent).toBe('Run calculation');
    expect(host.textContent).not.toContain('HTML export label');
    expect(host.querySelector('iframe')).toBeNull();
  });
});
//=============================================================================
describe('FigureControls button label alignment', () => {
  it('places the label with HorizontalAlignment and VerticalAlignment', () => {
    const { host } = renderControls([
      control({ handle: 1, hAlign: 'right', vAlign: 'bottom', text: 'top\nbottom' }),
      control({ handle: 2, style: 'togglebutton', hAlign: 'left', vAlign: 'top' }),
    ]);
    const [push, toggle] = Array.from(host.querySelectorAll('button'));
    expect(push.style.display).toBe('flex');
    expect(push.style.alignItems).toBe('flex-end');
    expect(push.style.justifyContent).toBe('flex-end');
    expect(push.style.whiteSpace).toBe('pre-line');
    expect(push.style.top).toBe('30px');
    expect(toggle.style.alignItems).toBe('flex-start');
    expect(toggle.style.justifyContent).toBe('flex-start');
  });

  it('centers the label when no alignment is sent', () => {
    const { host } = renderControls([control()]);
    const button = host.querySelector('button');
    expect(button?.style.alignItems).toBe('center');
    expect(button?.style.justifyContent).toBe('center');
  });
});
//=============================================================================
describe('FigureControls tab groups', () => {
  it('keeps top tabs inside the control so a group at the canvas edge stays visible', () => {
    const { host } = renderControls([
      control({
        style: 'tabgroup',
        items: ['Component gallery', 'Grid layout'],
        data: { tabLocation: 'top' },
      }),
    ]);
    const header = host.querySelector('.figure-uicontrol > div');
    expect(header).not.toBeNull();
    expect(header?.style.top).toBe('0px');
    expect(header?.style.bottom).toBe('');
    expect(Array.from(host.querySelectorAll('button')).map((button) => button.textContent)).toEqual(
      ['Component gallery', 'Grid layout']
    );
  });

  it.each(['top', 'bottom', 'left', 'right'])(
    'keeps every %s tab the same size whichever tab is selected',
    (tabLocation) => {
      const tabGroup = (value: number) =>
        control({
          style: 'tabgroup',
          items: ['One', 'Two', 'Three'],
          value,
          data: { tabLocation },
        });
      const { host, update } = renderControls([tabGroup(1)]);
      // everything that sizes a tab: only its background tells the selection
      const sizing = () =>
        Array.from(host.querySelectorAll('button')).map((button) => {
          const names = Array.from(button.style);
          const rest = Object.fromEntries(
            names
              .filter((name) => !name.startsWith('background'))
              .map((name) => [name, button.style.getPropertyValue(name)])
          );
          return { rest, background: button.style.backgroundColor };
        });
      const first = sizing();
      expect(new Set(first.map((tab) => JSON.stringify(tab.rest))).size).toBe(1);
      expect(first[0].background).not.toBe(first[1].background);
      update([tabGroup(2)]);
      const second = sizing();
      expect(second.map((tab) => tab.rest)).toEqual(first.map((tab) => tab.rest));
      expect(second[1].background).toBe(first[0].background);
    }
  );

  it('honours a vertical tab location', () => {
    const { host } = renderControls([
      control({ style: 'tabgroup', items: ['One', 'Two'], data: { tabLocation: 'left' } }),
    ]);
    const header = host.querySelector('.figure-uicontrol > div');
    expect(header?.style.flexDirection).toBe('column');
    expect(header?.style.left).toBe('0px');
    expect(header?.style.top).toBe('0px');
  });
});
//=============================================================================
describe('FigureControls uitree', () => {
  const tree = (expanded: boolean): UIControl =>
    control({
      handle: 7,
      style: 'tree',
      text: '',
      w: 160,
      h: 120,
      data: { nodes: [{ text: 'Fruits', handle: 5, expanded, children: [{ text: 'Apple' }] }] },
    });
  const toggle = (details: HTMLDetailsElement, open: boolean): void => {
    act(() => {
      details.open = open;
      details.dispatchEvent(new Event('toggle'));
    });
  };

  it('follows the node expanded state and reports user toggles', () => {
    const { host, update, onAction } = renderControls([tree(false)]);
    const details = host.querySelector('details') as HTMLDetailsElement;
    expect(details.open).toBe(false);
    toggle(details, true);
    expect(onAction).toHaveBeenCalledTimes(1);
    expect(onAction.mock.calls[0].slice(1)).toEqual([1, '5']);
    // engine echo: the model now matches, no new action
    update([tree(true)]);
    expect(details.open).toBe(true);
    toggle(details, true);
    expect(onAction).toHaveBeenCalledTimes(1);
    toggle(details, false);
    expect(onAction.mock.calls[1].slice(1)).toEqual([-1, '5']);
  });

  it('renames a node of an editable tree after a double-click', () => {
    const editable = control({
      handle: 7,
      style: 'tree',
      text: '',
      data: { nodes: [{ text: 'Apple', handle: 5 }], editableNodes: true },
    });
    const { host, onAction } = renderControls([editable]);
    const label = host.querySelector('li span') as HTMLElement;
    act(() => {
      label.dispatchEvent(new MouseEvent('dblclick', { bubbles: true }));
    });
    const input = host.querySelector('li input') as HTMLInputElement;
    expect(input.value).toBe('Apple');
    input.value = 'Pear';
    act(() => {
      input.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }));
    });
    expect(onAction).toHaveBeenCalledWith(
      expect.objectContaining({ handle: 7 }),
      3,
      JSON.stringify({ node: 5, text: 'Pear' })
    );
    expect(host.querySelector('li input')).toBeNull();
  });

  it('keeps the node text fixed when the tree is not editable', () => {
    const { host } = renderControls([tree(true)]);
    const label = host.querySelector('li span') as HTMLElement;
    act(() => {
      label.dispatchEvent(new MouseEvent('dblclick', { bubbles: true }));
    });
    expect(host.querySelector('li input')).toBeNull();
  });

  it('shows the check boxes of a checkbox tree and reports a click on one', () => {
    const { host, onAction } = renderControls([
      control({
        handle: 8,
        style: 'tree',
        text: '',
        w: 160,
        h: 120,
        data: {
          checkbox: true,
          nodes: [
            {
              text: 'Fruits',
              handle: 5,
              expanded: true,
              checked: 'mixed',
              children: [
                { text: 'Apple', handle: 6, checked: true },
                { text: 'Pear', handle: 9 },
              ],
            },
          ],
        },
      }),
    ]);
    const boxes = host.querySelectorAll<HTMLInputElement>('input[type="checkbox"]');
    expect(boxes.length).toBe(3);
    expect(boxes[0].indeterminate).toBe(true);
    expect(boxes[0].checked).toBe(false);
    expect(boxes[1].checked).toBe(true);
    expect(boxes[2].checked).toBe(false);
    act(() => boxes[2].click());
    expect(onAction.mock.calls[0].slice(1)).toEqual([2, '9']);
    act(() => boxes[1].click());
    expect(onAction.mock.calls[1].slice(1)).toEqual([-2, '6']);
  });

  it('shows no check box on a plain tree', () => {
    const { host } = renderControls([tree(true)]);
    expect(host.querySelectorAll('input[type="checkbox"]').length).toBe(0);
  });
});
//=============================================================================
describe('FigureControls uicontrol slider and listbox', () => {
  const slider = control({
    style: 'slider',
    min: 0,
    max: 20,
    value: 10,
    data: { sliderStep: [0.1, 0.25] },
  });

  it('steps a slider by SliderStep with the arrow and page keys, within its range', () => {
    expect(sliderKeyValue(slider, 10, 'ArrowUp')).toBeCloseTo(12, 12);
    expect(sliderKeyValue(slider, 10, 'ArrowLeft')).toBeCloseTo(8, 12);
    expect(sliderKeyValue(slider, 10, 'PageUp')).toBeCloseTo(15, 12);
    expect(sliderKeyValue(slider, 18, 'PageUp')).toBe(20);
    expect(sliderKeyValue(slider, 3, 'PageDown')).toBe(0);
    expect(sliderKeyValue(slider, 10, 'Home')).toBe(0);
    expect(sliderKeyValue(slider, 10, 'End')).toBe(20);
    expect(sliderKeyValue(slider, 10, 'a')).toBeNull();
    expect(sliderKeyValue(control({ style: 'slider' }), 0.5, 'ArrowUp')).toBeNull();
  });

  it('sends the stepped value of a key on the slider', () => {
    const { host, onAction } = renderControls([slider]);
    const input = host.querySelector('input[type="range"]') as HTMLInputElement;
    act(() => {
      input.dispatchEvent(new KeyboardEvent('keydown', { key: 'PageUp', bubbles: true }));
    });
    expect(onAction).toHaveBeenCalledTimes(1);
    expect(onAction.mock.calls[0][1]).toBeCloseTo(15, 12);
  });

  it('scrolls a listbox to ListboxTop', () => {
    const { host } = renderControls([
      control({
        style: 'listbox',
        h: 40,
        items: ['a', 'b', 'c', 'd', 'e', 'f'],
        value: 1,
        data: { listboxTop: 4 },
      }),
    ]);
    const select = host.querySelector('select') as HTMLSelectElement;
    expect(select.dataset.listboxTop).toBe('4');
  });
});
//=============================================================================
describe('FigureControls placeholders', () => {
  it('shows the placeholder of an empty edit field, spinner and date picker', () => {
    const { host } = renderControls([
      control({ handle: 1, style: 'edit', text: '', data: { placeholder: 'Name' } }),
      control({ handle: 2, style: 'spinner', text: '', data: { placeholder: 'Count' } }),
      control({ handle: 3, style: 'date', text: '', data: { placeholder: 'Pick a date' } }),
    ]);
    const inputs = host.querySelectorAll('input');
    expect(inputs[0].placeholder).toBe('Name');
    expect(inputs[1].placeholder).toBe('Count');
    expect(inputs[2].placeholder).toBe('Pick a date');
    // an empty date keeps a text box so the placeholder shows
    expect(inputs[2].type).toBe('text');
  });
  it('keeps the date box for a date picker holding a value', () => {
    const { host } = renderControls([
      control({ style: 'date', text: '2026-12-07', data: { placeholder: 'Pick a date' } }),
    ]);
    expect(host.querySelector('input')?.type).toBe('date');
  });
  it('shows the placeholder of a drop-down without items', () => {
    const { host } = renderControls([
      control({ style: 'popupmenu', text: '', items: [], data: { placeholder: 'Choose' } }),
    ]);
    const options = host.querySelectorAll('option');
    expect(options).toHaveLength(1);
    expect(options[0].textContent).toBe('Choose');
    expect(options[0].disabled).toBe(true);
  });
});
//=============================================================================
describe('FigureControls uitable cell styles', () => {
  const plain = {
    background: 'rgb(255,255,255)',
    color: 'rgb(33,33,33)',
    bold: false,
    italic: false,
    fontFamily: '',
    align: 'left',
  };
  it('draws each cell with the look the engine resolved for it', () => {
    const { host } = renderControls([
      control({
        handle: 9,
        style: 'table',
        text: '',
        w: 300,
        h: 100,
        data: {
          columns: ['A', 'B'],
          columnWidths: [100, 100],
          rows: [
            ['x', '1'],
            ['y', '22'],
          ],
          rowColors: ['rgb(255,255,255)'],
          styles: [
            plain,
            { ...plain, align: 'right' },
            {
              background: 'rgb(255,153,0)',
              color: 'rgb(255,0,0)',
              bold: true,
              italic: true,
              fontFamily: '"Courier New", monospace',
              align: 'center',
            },
          ],
          cellStyles: [
            [0, 1],
            [2, 1],
          ],
        },
      }),
    ]);
    const cells = Array.from(host.querySelectorAll<HTMLElement>('[role="gridcell"]'));
    expect(cells).toHaveLength(4);
    expect(cells[0].style.background).toBe('rgb(255, 255, 255)');
    expect(cells[1].style.justifyContent).toBe('flex-end');
    const styled = cells[2];
    expect(styled.style.background).toBe('rgb(255, 153, 0)');
    expect(styled.style.color).toBe('rgb(255, 0, 0)');
    expect(styled.style.fontWeight).toBe('bold');
    expect(styled.style.fontStyle).toBe('italic');
    expect(styled.style.fontFamily).toContain('Liberation Mono');
    expect(styled.style.justifyContent).toBe('center');
    expect(cells[0].style.fontWeight).toBe('normal');
  });
});
//=============================================================================
describe('FigureControls uicontrol text and tabs', () => {
  it('draws the font weight, angle and text alignment of the uicontrol', () => {
    const { host } = renderControls([
      control({ handle: 1, style: 'text', text: 'Title', bold: true, hAlign: 'left' }),
      control({ handle: 2, style: 'edit', text: 'x', italic: true, hAlign: 'right' }),
      control({ handle: 3, style: 'text', text: 'Mid' }),
    ]);
    const [title, mid] = Array.from(host.querySelectorAll<HTMLElement>('span.figure-uicontrol'));
    expect(title.style.fontWeight).toBe('bold');
    expect(title.style.justifyContent).toBe('flex-start');
    expect(mid.style.fontWeight).toBe('');
    expect(mid.style.justifyContent).toBe('center');
    const edit = host.querySelector('input') as HTMLInputElement;
    expect(edit.style.fontStyle).toBe('italic');
    expect(edit.style.textAlign).toBe('right');
  });

  it('keeps repeated spaces, sits at the top and draws the FontName family', () => {
    const { host } = renderControls([
      control({
        handle: 1,
        style: 'text',
        text: '9.2  32.2',
        fontFamily: '"Courier New", monospace',
      }),
      control({ handle: 2, style: 'text', text: 'plain' }),
    ]);
    const [mono, plain] = Array.from(host.querySelectorAll<HTMLElement>('span.figure-uicontrol'));
    expect(mono.textContent).toBe('9.2  32.2');
    expect(mono.style.whiteSpace).toBe('pre-wrap');
    expect(mono.style.alignItems).toBe('flex-start');
    expect(mono.style.fontFamily).toBe('Liberation Mono, monospace');
    expect(plain.style.fontFamily).toBe('');
  });

  it('gives the tab bar the height the engine keeps out of the page', () => {
    const { host } = renderControls([
      control({
        style: 'tabgroup',
        text: '',
        items: ['Day', 'Week'],
        value: 1,
        x: 0,
        y: 0,
        w: 400,
        h: 300,
        data: { tabLocation: 'top', tabBarSize: 21 },
      }),
    ]);
    const tabs = Array.from(host.querySelectorAll('button'));
    expect(tabs.map((b) => b.textContent)).toEqual(['Day', 'Week']);
    expect(tabs.every((b) => b.style.height === '21px')).toBe(true);
  });

  it('draws the tab bar with the theme colors and each title with its tab color', () => {
    const { host } = renderControls([
      control({
        style: 'tabgroup',
        text: '',
        items: ['Day', 'Week'],
        value: 1,
        x: 0,
        y: 0,
        w: 400,
        h: 300,
        data: {
          tabLocation: 'top',
          barColor: 'rgb(51,51,51)',
          borderColor: 'rgb(97,97,97)',
          tabColors: ['rgb(217,217,217)', 'rgb(255,255,0)'],
          tabBackgrounds: ['rgb(33,33,33)', 'rgb(51,0,0)'],
        },
      }),
    ]);
    const tabs = Array.from(host.querySelectorAll('button'));
    expect(tabs[0].style.background).toBe('rgb(33, 33, 33)');
    expect(tabs[1].style.background).toBe('rgb(51, 51, 51)');
    expect(tabs[0].style.color).toBe('rgb(217, 217, 217)');
    expect(tabs[1].style.color).toBe('rgb(255, 255, 0)');
    expect((tabs[0].parentElement as HTMLElement).style.background).toBe('rgb(51, 51, 51)');
  });
});
//=============================================================================
describe('FigureControls table theme', () => {
  it('paints headers, row numbers and the empty area with the colors it is given', () => {
    const { host } = renderControls([
      control({
        handle: 9,
        style: 'table',
        text: '',
        w: 300,
        h: 150,
        background: 'rgb(18,18,18)',
        data: {
          columns: ['A'],
          columnWidths: [100],
          rows: [['1']],
          headerHeight: 27,
          rowHeight: 22,
          rowHeaderWidth: 40,
          rowLabels: ['1'],
          numberedRows: true,
          rowColors: ['rgb(18,18,18)', 'rgb(33,33,33)'],
          headerColor: 'rgb(33,33,33)',
          headerTextColor: 'rgb(217,217,217)',
          rowNumberColor: 'rgb(140,140,140)',
          emptyColor: 'rgb(18,18,18)',
          dark: true,
        },
      }),
    ]);
    const grid = host.querySelector<HTMLElement>('[role="grid"]')!;
    expect(grid.style.background).toBe('rgb(18, 18, 18)');
    const header = host.querySelector<HTMLElement>('[role="columnheader"]')!;
    expect(header.style.background).toBe('rgb(33, 33, 33)');
    expect(header.style.color).toBe('rgb(217, 217, 217)');
    const rowHeader = host.querySelector<HTMLElement>('[role="rowheader"]')!;
    expect(rowHeader.style.background).toBe('rgb(33, 33, 33)');
    expect(rowHeader.style.color).toBe('rgb(140, 140, 140)');
  });

  it('cuts a control out of a scroll viewport and draws the scroll bars', () => {
    const onAction = vi.fn();
    const { host } = renderControls(
      [
        control({ handle: 7, style: 'pushbutton', text: 'Low', clipInset: [4, 0, 0, 0] }),
        control({
          handle: 5,
          style: 'scrollbars',
          text: '',
          x: 0,
          y: 0,
          w: 198,
          h: 148,
          data: {
            scroll: {
              x: 1,
              y: 174,
              minY: 1,
              maxX: 1,
              maxY: 174,
              viewWidth: 181,
              viewHeight: 148,
              bar: 17,
              vertical: true,
              horizontal: false,
            },
          },
        }),
      ],
      onAction
    );
    const button = host.querySelector<HTMLElement>('button')!;
    expect(button.style.clipPath).toBe('inset(4px 0px 0px)');
    const thumb = host.querySelector<HTMLElement>('[role="scrollbar"]')!;
    expect(thumb.getAttribute('aria-orientation')).toBe('vertical');
    expect(thumb.style.top).toBe('17px');
    // the wheel over the viewport scrolls the container
    act(() => {
      button.dispatchEvent(
        new WheelEvent('wheel', {
          deltaY: 30,
          clientX: 10,
          clientY: 10,
          bubbles: true,
          cancelable: true,
        })
      );
    });
    expect(onAction).toHaveBeenCalledWith(
      expect.objectContaining({ handle: 5, style: 'scrollbars' }),
      0,
      JSON.stringify({ scroll: [1, 144] })
    );
  });

  it('shows the bars of a container scrolled away only under the pointer', () => {
    const { host } = renderControls([
      control({
        handle: 5,
        style: 'scrollbars',
        text: '',
        x: 0,
        y: 0,
        w: 198,
        h: 148,
        data: {
          scroll: {
            x: 1,
            y: 100,
            minY: 1,
            maxX: 1,
            maxY: 174,
            viewWidth: 181,
            viewHeight: 148,
            bar: 17,
            vertical: true,
            horizontal: false,
          },
        },
      }),
    ]);
    expect(host.querySelector('[role="scrollbar"]')).toBeNull();
    expect(host.innerHTML).toContain('rgb(250,250,250)');
    const strip = host.querySelector<HTMLElement>('.figure-uicontrol--scrollbars > div')!;
    act(() => {
      strip.dispatchEvent(new PointerEvent('pointerover', { bubbles: true }));
    });
    expect(host.querySelector('[role="scrollbar"]')).not.toBeNull();
    expect(host.innerHTML).toContain('rgb(193,193,193)');
  });

  it('lets a table take the focus, so its KeyPressFcn gets the keys', () => {
    const { host } = renderControls([
      control({ handle: 9, style: 'table', text: '', data: { columns: ['A'], rows: [['1']] } }),
    ]);
    const grid = host.querySelector<HTMLElement>('[role="grid"]')!;
    expect(grid.tabIndex).toBe(0);
    expect(grid.getAttribute('data-control-handle')).toBe('9');
  });

  it('moves a column when its header is dropped on another one', () => {
    const onAction = vi.fn();
    const data = {
      columns: ['C', 'A', 'B'],
      headerHeight: 27,
      rows: [['3', '1', '2']],
      columnOrder: [2, 0, 1],
      rearrangeable: true,
    };
    const { host } = renderControls(
      [control({ handle: 9, style: 'table', text: '', data })],
      onAction
    );
    const headers = host.querySelectorAll<HTMLElement>('[role="columnheader"]');
    expect(headers[0].getAttribute('draggable')).toBe('true');
    act(() => {
      headers[0].dispatchEvent(new Event('dragstart', { bubbles: true }));
      headers[2].dispatchEvent(new Event('drop', { bubbles: true }));
    });
    expect(onAction).toHaveBeenCalledWith(
      expect.objectContaining({ handle: 9 }),
      0,
      JSON.stringify({ rearrange: [0, 2] })
    );
  });

  it('keeps headers fixed when the columns cannot be rearranged', () => {
    const data = { columns: ['A', 'B'], headerHeight: 27, rows: [['1', '2']], columnOrder: [0, 1] };
    const { host } = renderControls([control({ handle: 9, style: 'table', text: '', data })]);
    const headers = host.querySelectorAll<HTMLElement>('[role="columnheader"]');
    expect(headers[0].getAttribute('draggable')).toBeNull();
  });

  it('sorts by a sortable column when its header is clicked and marks the sorted one', () => {
    const onAction = vi.fn();
    const data = {
      columns: ['A', 'B'],
      headerHeight: 27,
      rows: [['1', '2']],
      columnOrder: [0, 1],
      sortable: [false, true],
      sortColumn: 1,
      sortAscending: false,
    };
    const { host } = renderControls(
      [control({ handle: 9, style: 'table', text: '', data })],
      onAction
    );
    const headers = host.querySelectorAll<HTMLElement>('[role="columnheader"]');
    act(() => {
      headers[0].click();
    });
    expect(onAction).not.toHaveBeenCalled();
    act(() => {
      headers[1].click();
    });
    expect(onAction).toHaveBeenCalledWith(
      expect.objectContaining({ handle: 9 }),
      0,
      JSON.stringify({ sort: 1 })
    );
    expect(headers[1].textContent).toBe('B▼');
    expect(headers[0].textContent).toBe('A');
  });

  it('draws logical values as check boxes and toggles them in an editable column', () => {
    const onAction = vi.fn();
    const data = {
      columns: ['A', 'B'],
      headerHeight: 27,
      rowHeight: 23,
      columnWidths: [80, 80],
      rows: [
        ['true', 'false'],
        ['1', 'true'],
      ],
      columnOrder: [0, 1],
      editable: [false, true],
      checks: [
        [1, 0],
        [-1, 1],
      ],
    };
    const { host } = renderControls(
      [control({ handle: 9, style: 'table', text: '', data })],
      onAction
    );
    const boxes = host.querySelectorAll<HTMLElement>('[role="gridcell"][aria-checked]');
    expect(boxes.length).toBe(3);
    // a box is drawn instead of the text, with a mark when checked
    expect(boxes[0].textContent).toBe('');
    expect(boxes[0].querySelector('polyline')).not.toBeNull();
    expect(boxes[1].querySelector('polyline')).toBeNull();
    // the read-only column ignores a click
    act(() => {
      boxes[0].click();
    });
    expect(onAction).not.toHaveBeenCalled();
    act(() => {
      boxes[1].click();
    });
    expect(onAction).toHaveBeenCalledWith(
      expect.objectContaining({ handle: 9 }),
      0,
      JSON.stringify({ row: 0, col: 1, value: 'true' })
    );
    // a number keeps its text
    const cells = host.querySelectorAll<HTMLElement>('[role="gridcell"]');
    expect(cells[2].textContent).toBe('1');
  });
});
//=============================================================================
describe('FigureControls standard interactive widgets', () => {
  it('routes edits, selections, dates and switches with their authored values', () => {
    const controls = [
      control({ handle: 1, style: 'edit', text: 'alpha' }),
      control({ handle: 2, style: 'spinner', text: '2', min: 1, max: 4 }),
      control({ handle: 3, style: 'checkbox', text: 'Enabled', value: 0 }),
      control({ handle: 4, style: 'radiobutton', text: 'Choice', value: 0 }),
      control({ handle: 5, style: 'slider', text: 'Level', value: 0.5 }),
      control({ handle: 6, style: 'popupmenu', items: ['One', 'Two'], value: 1 }),
      control({
        handle: 7,
        style: 'listbox',
        items: ['One', 'Two', 'Three'],
        data: { multiselect: true, selected: [1, 3] },
      }),
      control({ handle: 8, style: 'date', text: '2026-12-16' }),
      control({ handle: 9, style: 'switch', items: ['Off', 'On'], value: 0 }),
    ];
    const { host, onAction } = renderControls(controls);
    const text = host.querySelector<HTMLInputElement>('input[type="text"]')!;
    const spinner = host.querySelector<HTMLInputElement>('input[type="number"]')!;
    const checkbox = host.querySelector<HTMLInputElement>('input[type="checkbox"]')!;
    const radio = host.querySelector<HTMLInputElement>('input[type="radio"]')!;
    const slider = host.querySelector<HTMLInputElement>('input[type="range"]')!;
    const date = host.querySelector<HTMLInputElement>('input[type="date"]')!;
    const selects = host.querySelectorAll<HTMLSelectElement>('select');

    act(() => {
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(text, 'beta');
      text.dispatchEvent(new Event('focusout', { bubbles: true }));
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(spinner, '3');
      spinner.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'Enter' }));
      checkbox.click();
      radio.click();
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(
        slider,
        '0.8'
      );
      slider.dispatchEvent(new Event('change', { bubbles: true }));
      Object.getOwnPropertyDescriptor(HTMLSelectElement.prototype, 'value')!.set!.call(
        selects[0],
        '2'
      );
      selects[0].dispatchEvent(new Event('change', { bubbles: true }));
      selects[1].options[0].selected = true;
      selects[1].options[2].selected = true;
      selects[1].dispatchEvent(new Event('change', { bubbles: true }));
      Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!.call(
        date,
        '2026-12-17'
      );
      date.dispatchEvent(new Event('change', { bubbles: true }));
    });
    const switchButton = host.querySelector<SVGElement>('svg[role="button"][aria-label="Off/On"]')!;
    act(() => switchButton.dispatchEvent(new MouseEvent('click', { bubbles: true })));

    expect(onAction).toHaveBeenCalledWith(controls[0], 0.25, 'beta');
    expect(onAction).toHaveBeenCalledWith(controls[1], 0, '3');
    expect(onAction).toHaveBeenCalledWith(controls[2], 1, 'Enabled');
    expect(onAction).toHaveBeenCalledWith(controls[3], 1, 'Choice');
    expect(onAction).toHaveBeenCalledWith(controls[4], 0.8, 'Level');
    expect(onAction).toHaveBeenCalledWith(controls[5], 2, 'Run calculation');
    expect(onAction).toHaveBeenCalledWith(controls[6], 0, '[1,3]');
    expect(onAction).toHaveBeenCalledWith(controls[7], 0, '2026-12-17');
    expect(onAction).toHaveBeenCalledWith(controls[8], 1, 'Run calculation');
  });
});
//=============================================================================
describe('focus and editing as the engine allows', () => {
  it('leaves an inactive control out of the tab order', () => {
    const { host } = renderControls([
      control({ handle: 1, style: 'edit', text: 'a', inactive: true }),
      control({ handle: 2, style: 'edit', text: 'b' }),
    ]);
    const fields = host.querySelectorAll('input');
    expect(fields[0].tabIndex).toBe(-1);
    expect(fields[1].tabIndex).toBe(0);
  });
  it('keeps the tab order of the engine: the order of the list', () => {
    const { host } = renderControls([
      control({ handle: 3, style: 'edit', text: 'c' }),
      control({ handle: 1, style: 'pushbutton', text: 'a' }),
    ]);
    const order = [...host.querySelectorAll('[data-control-handle]')].map((el) =>
      el.getAttribute('data-control-handle')
    );
    expect(order).toEqual(['3', '1']);
  });
  it('shows a field that is not editable as read only', () => {
    const { host } = renderControls([
      control({ handle: 1, style: 'edit', text: 'a', readOnly: true }),
      control({ handle: 2, style: 'spinner', text: '1', readOnly: true }),
      control({ handle: 3, style: 'edit', text: 'b' }),
    ]);
    const fields = host.querySelectorAll('input');
    expect(fields[0].readOnly).toBe(true);
    expect(fields[1].readOnly).toBe(true);
    expect(fields[2].readOnly).toBe(false);
  });
});
//=============================================================================
describe('FigureControls numeric fields', () => {
  function typeIn(field: HTMLInputElement, value: string) {
    const setter = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!;
    act(() => {
      setter.call(field, value);
      field.dispatchEvent(new Event('input', { bubbles: true }));
    });
  }
  const spinner = () =>
    control({ style: 'spinner', text: '3.14', data: { editText: '3.141592653589793' } });
  it('shows the ValueDisplayFormat text out of focus and the full value in focus', () => {
    const { host } = renderControls([spinner()]);
    const field = host.querySelector('input[type="number"]') as HTMLInputElement;
    expect(host.querySelector('span[aria-hidden]')?.textContent).toBe('3.14');
    act(() => field.focus());
    expect(field.value).toBe('3.141592653589793');
    expect(host.querySelector('span[aria-hidden]')).toBeNull();
  });
  it('sends nothing when the entry is left unchanged', () => {
    const { host, onAction } = renderControls([spinner()]);
    const field = host.querySelector('input[type="number"]') as HTMLInputElement;
    act(() => field.focus());
    act(() => field.blur());
    expect(onAction).not.toHaveBeenCalled();
    expect(host.querySelector('span[aria-hidden]')?.textContent).toBe('3.14');
  });
  it('gives a spinner a number box and a numeric edit field a text box without steppers', () => {
    const { host } = renderControls([
      spinner(),
      control({
        handle: 9,
        style: 'numeric',
        text: '1234.6',
        min: 0,
        max: 10000,
        data: { editText: '1234.5678' },
      }),
    ]);
    const spin = host.querySelector('input[data-control-handle="1"]') as HTMLInputElement;
    const numeric = host.querySelector('input[data-control-handle="9"]') as HTMLInputElement;
    expect(spin.type).toBe('number');
    expect(numeric.type).toBe('text');
    expect(numeric.inputMode).toBe('decimal');
    expect(numeric.hasAttribute('min')).toBe(false);
    expect(numeric.hasAttribute('max')).toBe(false);
    expect(host.querySelectorAll('span[aria-hidden]')[1]?.textContent).toBe('1234.6');
    act(() => numeric.focus());
    expect(numeric.value).toBe('1234.5678');
  });
  it('sends a new entry once, on Enter, and not again when the focus leaves', () => {
    const { host, onAction } = renderControls([spinner()]);
    const field = host.querySelector('input[type="number"]') as HTMLInputElement;
    act(() => field.focus());
    typeIn(field, '2.5');
    act(() => {
      field.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }));
    });
    act(() => field.blur());
    expect(onAction).toHaveBeenCalledTimes(1);
    expect(onAction.mock.calls[0][2]).toBe('2.5');
  });
});
//=============================================================================
