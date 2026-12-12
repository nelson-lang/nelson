//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// SVG face of uiswitch, uitoggleswitch and uirockerswitch. The face is drawn
// upright (On at the top, Off at the bottom) and turned a quarter for a
// horizontal switch (On on the right); the state labels stay upright.
//=============================================================================
export type SwitchKind = 'slider' | 'toggle' | 'rocker';
//=============================================================================
const BORDER = 'rgb(136,136,136)';
const TRACK = 'rgb(136,136,136)';
const THUMB = 'rgb(245,245,245)';
const RAISED = 'rgb(217,217,217)';
const PRESSED = 'rgb(166,166,166)';
const RIM_LIGHT = 'rgb(230,230,230)';
const RIM_SHADOW = 'rgb(191,191,191)';
const LEVER_SHADOW = 'rgb(140,140,140)';
//=============================================================================
export interface SwitchFaceOptions {
  kind: SwitchKind;
  on: boolean;
  vertical: boolean;
  x: number;
  y: number;
  w: number;
  h: number;
  fontSize: number;
  // attributes of the label font (family, size, weight, style)
  font: string;
  color: string;
  offLabel: string;
  onLabel: string;
}
//=============================================================================
export function switchFaceSvg(o: SwitchFaceOptions): string {
  const cx = o.x + o.w / 2;
  const cy = o.y + o.h / 2;
  // the face in its upright frame: thickness across, length along
  const t = o.vertical ? o.w : o.h;
  const length = o.vertical ? o.h : o.w;
  const x0 = cx - t / 2;
  const y0 = cy - length / 2;
  let body: string;
  if (o.kind === 'toggle') {
    body = toggleFace(cx, cy, t, length, o.on);
  } else if (o.kind === 'rocker') {
    body = rockerFace(x0, y0, t, length, o.on);
  } else {
    body = sliderFace(x0, y0, t, length, o.on);
  }
  const turned = o.vertical ? body : `<g transform="rotate(90 ${cx} ${cy})">${body}</g>`;
  return turned + switchLabels(o, cx, cy);
}
//=============================================================================
// Off on the left and On on the right of a horizontal switch, On above and Off below a
// vertical one: 7 and 6 pixels from the sides, 10 and 9 pixels from the ends.
function switchLabels(o: SwitchFaceOptions, cx: number, cy: number): string {
  const text = (tx: number, ty: number, anchor: string, value: string): string =>
    value
      ? `<text x="${tx}" y="${ty}" ${o.font} text-anchor="${anchor}" fill="${o.color}">${escapeText(
          value
        )}</text>`
      : '';
  const capHeight = o.fontSize * 0.72;
  if (o.vertical) {
    return (
      text(cx, o.y - 10, 'middle', o.onLabel) +
      text(cx, o.y + o.h + 9 + capHeight, 'middle', o.offLabel)
    );
  }
  const baseline = cy + capHeight / 2;
  return (
    text(o.x - 7, baseline, 'end', o.offLabel) + text(o.x + o.w + 6, baseline, 'start', o.onLabel)
  );
}
//=============================================================================
// a rounded track filling the switch, its round thumb at the chosen end
function sliderFace(x0: number, y0: number, t: number, length: number, on: boolean): string {
  const r = t / 2;
  const thumbY = on ? y0 + r : y0 + length - r;
  return (
    `<rect x="${x0}" y="${y0}" width="${t}" height="${length}" rx="${r}" fill="${TRACK}"/>` +
    `<circle cx="${x0 + r}" cy="${thumbY}" r="${Math.max(0, r - 2)}" fill="${THUMB}"/>`
  );
}
//=============================================================================
// a rounded body split in two: the half of the chosen state is pressed in
function rockerFace(x0: number, y0: number, t: number, length: number, on: boolean): string {
  const r = t / 2;
  // the pressed half is the larger one
  const mid = y0 + length / 2 + (on ? -0.05 * t : 0.1 * t);
  const rim = t * 0.15;
  const top = (dy: number, fill: string): string =>
    `<path d="M${x0} ${mid + dy} L${x0} ${y0 + r + dy} A${r} ${r} 0 0 1 ${x0 + t} ${y0 + r + dy} L${
      x0 + t
    } ${mid + dy} Z" fill="${fill}"/>`;
  const bottom = (dy: number, fill: string): string =>
    `<path d="M${x0} ${mid + dy} L${x0} ${y0 + length - r + dy} A${r} ${r} 0 0 0 ${x0 + t} ${
      y0 + length - r + dy
    } L${x0 + t} ${mid + dy} Z" fill="${fill}"/>`;
  // Off presses the top half, its rim lit; On presses the bottom half, its rim shaded
  const halves = on
    ? bottom(0, RIM_SHADOW) + bottom(-rim, THUMB) + top(0, RAISED)
    : top(0, RIM_LIGHT) + top(rim, PRESSED) + bottom(0, RAISED);
  return (
    halves +
    `<line x1="${x0}" y1="${mid}" x2="${x0 + t}" y2="${mid}" stroke="${BORDER}"/>` +
    `<rect x="${x0}" y="${y0}" width="${t}" height="${length}" rx="${r}" fill="none" ` +
    `stroke="${BORDER}"/>`
  );
}
//=============================================================================
// a ring at the pivot and a lever whose wide end leans toward the chosen state
function toggleFace(cx: number, cy: number, t: number, length: number, on: boolean): string {
  const ringRadius = t * 0.34;
  const narrow = t * 0.15;
  const wide = t * 0.4;
  const reach = length / 2 - wide - 2;
  const end = on ? cy - reach : cy + reach;
  const lever = (dy: number, fill: string, stroke: string): string =>
    `<path d="${leverPath(cx, cy + dy, narrow, end + dy, wide)}" fill="${fill}"${
      stroke ? ` stroke="${stroke}"` : ''
    }/>`;
  return (
    `<circle cx="${cx}" cy="${cy}" r="${ringRadius}" fill="${RIM_LIGHT}" stroke="${BORDER}"/>` +
    lever(1.5, LEVER_SHADOW, '') +
    lever(0, THUMB, BORDER)
  );
}
//=============================================================================
// the outline of two circles on the same vertical line and their outer tangents
function leverPath(cx: number, y1: number, r1: number, y2: number, r2: number): string {
  const d = Math.abs(y2 - y1);
  if (d <= Math.abs(r2 - r1)) {
    return `M${cx - r2} ${y2} A${r2} ${r2} 0 1 0 ${cx + r2} ${y2} A${r2} ${r2} 0 1 0 ${
      cx - r2
    } ${y2} Z`;
  }
  const u = y2 > y1 ? 1 : -1;
  // angle of the tangent points from the axis that goes from the narrow to the wide circle
  const cosPhi = (r1 - r2) / d;
  const sinPhi = Math.sqrt(1 - cosPhi * cosPhi);
  const point = (yc: number, r: number, side: number): [number, number] => [
    cx + side * r * sinPhi,
    yc + u * r * cosPhi,
  ];
  const [ax, ay] = point(y1, r1, 1);
  const [bx, by] = point(y2, r2, 1);
  const [ex, ey] = point(y2, r2, -1);
  const [fx, fy] = point(y1, r1, -1);
  const sweepWide = u > 0 ? 1 : 0;
  return (
    `M${ax} ${ay} L${bx} ${by} A${r2} ${r2} 0 1 ${sweepWide} ${ex} ${ey} ` +
    `L${fx} ${fy} A${r1} ${r1} 0 0 ${sweepWide} ${ax} ${ay} Z`
  );
}
//=============================================================================
function escapeText(value: string): string {
  return value
    .replace(/&/g, '&amp;')
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;');
}
//=============================================================================
