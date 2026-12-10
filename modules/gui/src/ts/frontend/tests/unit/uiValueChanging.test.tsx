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
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { FigureControls } from '../../src/panels/FigureControls';
import { changingText } from '../../src/panels/uiValueChanging';
import type { UIControl } from '../../src/rpc/types';
//=============================================================================
// The live value of a slider or a field: ValueChangingFcn while the user drags or
// types, the value settled once the thumb is let go or the entry confirmed.
//=============================================================================
const mounted: Array<{ root: Root; host: HTMLDivElement }> = [];
let frames: FrameRequestCallback[] = [];
function control(overrides: Partial<UIControl> = {}): UIControl {
  return {
    handle: 7,
    style: 'slider',
    text: '',
    x: 0,
    y: 0,
    w: 160,
    h: 24,
    value: 0,
    min: 0,
    max: 100,
    fontSize: 12,
    enabled: true,
    ...overrides,
  };
}
function render(c: UIControl) {
  const onAction = vi.fn();
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  mounted.push({ root, host });
  act(() =>
    root.render(<FigureControls controls={[c]} onAction={onAction} onMenuSelect={vi.fn()} />)
  );
  return { host, onAction };
}
// a value typed or dragged: the input event React listens to
function input(el: HTMLInputElement, value: string) {
  const setter = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')!.set!;
  act(() => {
    setter.call(el, value);
    el.dispatchEvent(new Event('input', { bubbles: true }));
  });
}
function nextFrame() {
  const pending = frames;
  frames = [];
  act(() => pending.forEach((callback) => callback(0)));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
    frames.push(callback);
    return frames.length;
  });
});
afterEach(() => {
  for (const { root, host } of mounted.splice(0)) {
    act(() => root.unmount());
    host.remove();
  }
  frames = [];
  vi.unstubAllGlobals();
});
//=============================================================================
it('writes the live value as the engine reads it', () => {
  expect(changingText(3.5)).toBe('{"changing":3.5}');
  expect(changingText([1, 2])).toBe('{"changing":[1,2]}');
  expect(changingText('ab')).toBe('{"changing":"ab"}');
});
//=============================================================================
it('runs the slider callback when the thumb is let go, not while it moves', () => {
  const { host, onAction } = render(control());
  const slider = host.querySelector('input[type="range"]') as HTMLInputElement;
  input(slider, '20');
  input(slider, '40');
  nextFrame();
  // no ValueChangingFcn: nothing goes while the thumb moves
  expect(onAction).not.toHaveBeenCalled();
  act(() => {
    slider.dispatchEvent(new Event('change'));
  });
  expect(onAction).toHaveBeenCalledTimes(1);
  expect(onAction.mock.calls[0][1]).toBe(40);
  expect(onAction.mock.calls[0][2]).toBe('');
});
//=============================================================================
it('sends one live value per frame, the last before the settled one', () => {
  const { host, onAction } = render(control({ changing: true }));
  const slider = host.querySelector('input[type="range"]') as HTMLInputElement;
  input(slider, '20');
  input(slider, '30');
  nextFrame();
  expect(onAction.mock.calls.map((call) => call[2])).toEqual(['{"changing":30}']);
  input(slider, '45');
  act(() => {
    slider.dispatchEvent(new Event('change'));
  });
  expect(onAction.mock.calls.map((call) => call[2])).toEqual([
    '{"changing":30}',
    '{"changing":45}',
    '',
  ]);
  // the frame finds nothing left
  nextFrame();
  expect(onAction).toHaveBeenCalledTimes(3);
});
//=============================================================================
it('sends the text typed in a field, then the entry on Enter', () => {
  const { host, onAction } = render(control({ style: 'edit', text: 'a', changing: true }));
  const field = host.querySelector('input[type="text"]') as HTMLInputElement;
  input(field, 'ab');
  nextFrame();
  expect(onAction.mock.calls[0][2]).toBe('{"changing":"ab"}');
  act(() => {
    field.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }));
  });
  expect(onAction.mock.calls[1][2]).toBe('ab');
});
//=============================================================================
it('leaves out an entry of a spinner that is not a number', () => {
  const { host, onAction } = render(control({ style: 'spinner', text: '1', changing: true }));
  const field = host.querySelector('input[type="number"]') as HTMLInputElement;
  input(field, '');
  nextFrame();
  expect(onAction).not.toHaveBeenCalled();
  input(field, '4');
  nextFrame();
  expect(onAction.mock.calls[0][2]).toBe('{"changing":4}');
});
//=============================================================================
