//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { ScrollState, UIControl } from '../rpc/types';
export type { ScrollState };
//=============================================================================
export interface ScrollRect {
  x: number;
  y: number;
  w: number;
  h: number;
}
//=============================================================================
// One scroll bar: its track, the arrow buttons at both ends (back: up or left), the
// thumb and how far the thumb travels, in the pixels of the bars entry.
export interface ScrollBar {
  track: ScrollRect;
  back: ScrollRect;
  forward: ScrollRect;
  thumb: ScrollRect;
  travel: number;
  canBack: boolean;
  canForward: boolean;
}
//=============================================================================
const trackColor = 'rgb(241,241,241)';
const thumbColor = 'rgb(193,193,193)';
const cornerColor = 'rgb(220,220,220)';
const arrowColor = 'rgb(80,80,80)';
const arrowOffColor = 'rgb(163,163,163)';
// the empty place of bars not drawn: a light strip edged on both sides
const emptyTrackColor = 'rgb(250,250,250)';
const emptyEdgeColor = 'rgb(237,237,237)';
//=============================================================================
// The bars are drawn while the viewport is where it starts (the top-left of the content);
// once scrolled away, their place is left empty, as the reference does.
export function scrollBarsAtRest(state: ScrollState): boolean {
  return state.x <= 1 && state.y >= state.maxY;
}
//=============================================================================
// Location after moving the content by dx (to the right) and dy (down), in content
// pixels, kept in its range.
export function scrolledLocation(state: ScrollState, dx: number, dy: number): [number, number] {
  const clamp = (value: number, first: number, last: number) =>
    Math.min(Math.max(value, first), Math.max(first, last));
  return [
    clamp(Math.round(state.x + dx), 1, state.maxX),
    clamp(Math.round(state.y - dy), state.minY, state.maxY),
  ];
}
//=============================================================================
// The bars of a `width` x `height` entry, laid out as the reference draws them.
export function scrollBarLayout(
  state: ScrollState,
  width: number,
  height: number
): { vertical?: ScrollBar; horizontal?: ScrollBar; corner?: ScrollRect; scale: number } {
  const scale = width / (state.viewWidth + (state.vertical ? state.bar : 0)) || 1;
  const bar = state.bar * scale;
  const inset = 2 * scale;
  const thumbLength = (travel: number, view: number, range: number) =>
    Math.min(travel, Math.max(bar, (travel * view) / (range + view)));
  let vertical: ScrollBar | undefined;
  let horizontal: ScrollBar | undefined;
  if (state.vertical) {
    const length = height - (state.horizontal ? bar : 0);
    const range = state.maxY - state.minY;
    const size = thumbLength(length - 2 * bar, state.viewHeight * scale, range * scale);
    const travel = length - 2 * bar - size;
    // the location counts from the bottom, the track from the top
    const start = bar + (range > 0 ? (travel * (state.maxY - state.y)) / range : 0);
    const x = width - bar;
    vertical = {
      track: { x, y: 0, w: bar, h: length },
      back: { x, y: 0, w: bar, h: bar },
      forward: { x, y: length - bar, w: bar, h: bar },
      thumb: { x: x + inset, y: start, w: bar - 2 * inset, h: size },
      travel,
      canBack: state.y < state.maxY,
      canForward: state.y > state.minY,
    };
  }
  if (state.horizontal) {
    const length = width - (state.vertical ? bar : 0);
    const range = state.maxX - 1;
    const size = thumbLength(length - 2 * bar, state.viewWidth * scale, range * scale);
    const travel = length - 2 * bar - size;
    const start = bar + (range > 0 ? (travel * (state.x - 1)) / range : 0);
    const y = height - bar;
    horizontal = {
      track: { x: 0, y, w: length, h: bar },
      back: { x: 0, y, w: bar, h: bar },
      forward: { x: length - bar, y, w: bar, h: bar },
      thumb: { x: start, y: y + inset, w: size, h: bar - 2 * inset },
      travel,
      canBack: state.x > 1,
      canForward: state.x < state.maxX,
    };
  }
  const corner =
    vertical && horizontal ? { x: width - bar, y: height - bar, w: bar, h: bar } : undefined;
  return { vertical, horizontal, corner, scale };
}
//=============================================================================
// The bars of `c` as SVG, offset by (ox, oy): on the page and in a picture of the figure.
// Away from the rest location, only their empty place is drawn unless `revealed`.
export function scrollBarsSvg(c: UIControl, ox: number, oy: number, revealed = false): string {
  const state = c.data?.scroll;
  if (!state) return '';
  const layout = scrollBarLayout(state, c.w, c.h);
  const rect = (r: ScrollRect, fill: string) =>
    `<rect x="${ox + r.x}" y="${oy + r.y}" width="${r.w}" height="${r.h}" fill="${fill}"/>`;
  if (!revealed && !scrollBarsAtRest(state)) {
    const edge = layout.scale;
    let empty = '';
    if (layout.vertical) {
      const t = layout.vertical.track;
      empty +=
        rect(t, emptyTrackColor) +
        rect({ ...t, w: edge }, emptyEdgeColor) +
        rect({ ...t, x: t.x + t.w - edge, w: edge }, emptyEdgeColor);
    }
    if (layout.horizontal) {
      const t = layout.horizontal.track;
      empty +=
        rect(t, emptyTrackColor) +
        rect({ ...t, h: edge }, emptyEdgeColor) +
        rect({ ...t, y: t.y + t.h - edge, h: edge }, emptyEdgeColor);
    }
    if (layout.corner) {
      const r = layout.corner;
      empty +=
        rect(r, emptyTrackColor) +
        rect({ ...r, x: r.x + r.w - edge, w: edge }, emptyEdgeColor) +
        rect({ ...r, y: r.y + r.h - edge, h: edge }, emptyEdgeColor);
    }
    return empty;
  }
  // a small triangle pointing `toward` in the middle of an arrow button
  const arrow = (r: ScrollRect, toward: 'up' | 'down' | 'left' | 'right', on: boolean) => {
    const cx = ox + r.x + r.w / 2;
    const cy = oy + r.y + r.h / 2;
    const a = 3.5 * layout.scale;
    const b = 2 * layout.scale;
    const points = {
      up: [cx - a, cy + b, cx + a, cy + b, cx, cy - b],
      down: [cx - a, cy - b, cx + a, cy - b, cx, cy + b],
      left: [cx + b, cy - a, cx + b, cy + a, cx - b, cy],
      right: [cx - b, cy - a, cx - b, cy + a, cx + b, cy],
    }[toward];
    return `<polygon points="${points.join(' ')}" fill="${on ? arrowColor : arrowOffColor}"/>`;
  };
  let svg = '';
  if (layout.vertical) {
    const v = layout.vertical;
    svg +=
      rect(v.track, trackColor) +
      rect(v.thumb, thumbColor) +
      arrow(v.back, 'up', v.canBack) +
      arrow(v.forward, 'down', v.canForward);
  }
  if (layout.horizontal) {
    const h = layout.horizontal;
    svg +=
      rect(h.track, trackColor) +
      rect(h.thumb, thumbColor) +
      arrow(h.back, 'left', h.canBack) +
      arrow(h.forward, 'right', h.canForward);
  }
  if (layout.corner) svg += rect(layout.corner, cornerColor);
  return svg;
}
//=============================================================================
// The innermost scrollable container under (x, y), in overlay pixels.
export function scrollTargetAt(controls: UIControl[], x: number, y: number): UIControl | null {
  let best: UIControl | null = null;
  for (const c of controls) {
    if (c.style !== 'scrollbars' || !c.data?.scroll) continue;
    if (x < c.x || x > c.x + c.w || y < c.y || y > c.y + c.h) continue;
    if (!best || c.w * c.h < best.w * best.h) best = c;
  }
  return best;
}
//=============================================================================
// CSS clip-path of a control cut by the viewport of a scrollable container.
export function controlClipPath(inset: number[] | undefined): string | undefined {
  if (!inset || inset.length !== 4) return undefined;
  return `inset(${inset.map((value) => `${value}px`).join(' ')})`;
}
//=============================================================================
// `svg` of control `c` cut to what the viewport of its scrollable container shows.
export function clippedControlSvg(c: UIControl, svg: string): string {
  const inset = c.clipInset;
  if (!inset || inset.length !== 4) return svg;
  const [top, right, bottom, left] = inset;
  const x = c.x + left;
  const y = c.y + top;
  const w = Math.max(0, c.w - left - right);
  const h = Math.max(0, c.h - top - bottom);
  return (
    `<svg x="${x}" y="${y}" width="${w}" height="${h}" viewBox="${x} ${y} ${w} ${h}" ` +
    `overflow="hidden">${svg}</svg>`
  );
}
//=============================================================================
