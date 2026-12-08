//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it } from 'vitest';
import type { UIControl } from '../../src/rpc/types';
import {
  clippedControlSvg,
  controlClipPath,
  scrollBarLayout,
  scrollBarsAtRest,
  scrollBarsSvg,
  scrollTargetAt,
  scrolledLocation,
  type ScrollState,
} from '../../src/panels/figureScroll';
//=============================================================================
// a panel whose viewport shows the top of content 174 pixels taller than it
const tall: ScrollState = {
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
};
//=============================================================================
function bars(handle: number, x: number, y: number, w: number, h: number): UIControl {
  return {
    handle,
    style: 'scrollbars',
    text: '',
    x,
    y,
    w,
    h,
    value: 0,
    min: 0,
    max: 1,
    fontSize: 12,
    enabled: true,
    data: { scroll: tall },
  };
}
//=============================================================================
describe('figure scroll', () => {
  it('moves the viewport down the content and keeps it in its range', () => {
    // the wheel down shows lower content: the location goes toward its first value
    expect(scrolledLocation(tall, 0, 50)).toEqual([1, 124]);
    expect(scrolledLocation(tall, 0, 500)).toEqual([1, 1]);
    expect(scrolledLocation(tall, 0, -500)).toEqual([1, 174]);
    expect(scrolledLocation(tall, 40, 0)).toEqual([1, 174]);
    // a grid layout overflows downward, below 1
    expect(scrolledLocation({ ...tall, minY: -259, maxY: 1, y: 1 }, 0, 500)).toEqual([1, -259]);
  });

  it('lays the vertical bar out as the reference: arrows, then the thumb', () => {
    const top = scrollBarLayout(tall, 198, 148);
    expect(top.horizontal).toBeUndefined();
    expect(top.corner).toBeUndefined();
    const v = top.vertical!;
    expect(v.track).toEqual({ x: 181, y: 0, w: 17, h: 148 });
    expect(v.back).toEqual({ x: 181, y: 0, w: 17, h: 17 });
    expect(v.forward).toEqual({ x: 181, y: 131, w: 17, h: 17 });
    // at the top: the thumb follows the up arrow, which is off
    expect(v.thumb.y).toBe(17);
    expect(v.thumb.x).toBe(183);
    expect(v.thumb.w).toBe(13);
    expect(v.canBack).toBe(false);
    expect(v.canForward).toBe(true);
    const bottom = scrollBarLayout({ ...tall, y: 1 }, 198, 148).vertical!;
    expect(bottom.thumb.y + bottom.thumb.h).toBeCloseTo(131);
  });

  it('puts a corner between two bars', () => {
    const both = scrollBarLayout({ ...tall, horizontal: true, maxX: 50 }, 198, 165);
    expect(both.corner).toEqual({ x: 181, y: 148, w: 17, h: 17 });
    expect(both.horizontal?.track).toEqual({ x: 0, y: 148, w: 181, h: 17 });
  });

  it('scrolls the innermost container under the pointer', () => {
    const outer = bars(1, 0, 0, 300, 300);
    const inner = bars(2, 50, 50, 100, 100);
    expect(scrollTargetAt([outer, inner], 60, 60)?.handle).toBe(2);
    expect(scrollTargetAt([outer, inner], 10, 10)?.handle).toBe(1);
    expect(scrollTargetAt([outer, inner], 400, 10)).toBeNull();
  });

  it('draws the bars and cuts the controls in a picture of the figure', () => {
    const svg = scrollBarsSvg(bars(1, 10, 20, 198, 148), 10, 20);
    expect(svg).toContain('<rect x="191" y="20" width="17" height="148" fill="rgb(241,241,241)"/>');
    expect(svg).toContain('fill="rgb(163,163,163)"');
    expect(
      clippedControlSvg({ ...bars(2, 10, 20, 100, 22), clipInset: [5, 0, 0, 0] }, '<g/>')
    ).toBe(
      '<svg x="10" y="25" width="100" height="17" viewBox="10 25 100 17" overflow="hidden"><g/></svg>'
    );
    expect(clippedControlSvg(bars(2, 10, 20, 100, 22), '<g/>')).toBe('<g/>');
  });

  it('leaves the place of the bars empty once scrolled away from the top-left', () => {
    expect(scrollBarsAtRest(tall)).toBe(true);
    expect(scrollBarsAtRest({ ...tall, y: 164 })).toBe(false);
    expect(scrollBarsAtRest({ ...tall, maxX: 50, x: 2 })).toBe(false);
    const away = { ...bars(1, 10, 20, 198, 148), data: { scroll: { ...tall, y: 100 } } };
    const svg = scrollBarsSvg(away, 10, 20);
    expect(svg).toContain('<rect x="191" y="20" width="17" height="148" fill="rgb(250,250,250)"/>');
    expect(svg).toContain('<rect x="191" y="20" width="1" height="148" fill="rgb(237,237,237)"/>');
    expect(svg).toContain('<rect x="207" y="20" width="1" height="148" fill="rgb(237,237,237)"/>');
    expect(svg).not.toContain('rgb(193,193,193)');
    expect(scrollBarsSvg(away, 10, 20, true)).toContain('rgb(193,193,193)');
  });

  it('cuts a control to the viewport with a clip path', () => {
    expect(controlClipPath([5, 0, 0, 2])).toBe('inset(5px 0px 0px 2px)');
    expect(controlClipPath(undefined)).toBeUndefined();
  });
});
//=============================================================================
