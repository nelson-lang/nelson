//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { JSX } from 'react';
import { canonicalFigureFontFamily } from '../figureFonts';
//=============================================================================
// What a data tip on the point under the pointer would read: shown while the pointer
// rests there, never pinned. point is a top-origin fraction of the figure.
export interface HoverTip {
  point: [number, number];
  rows: { label: string; value: string }[];
  fontName: string;
  fontSize: number;
  axesHandle?: number;
}
//=============================================================================
// The tip of a 'hover' answer of the engine; jsonencode sends a lone row as an object.
export function hoverTipFromResult(result: { hover?: unknown } | null): HoverTip | null {
  const hover = result?.hover as
    | {
        found?: boolean;
        point?: number[];
        rows?: { label: string; value: string }[] | { label: string; value: string };
        fontName?: string;
        fontSize?: number;
        axesHandle?: number;
      }
    | undefined;
  if (!hover?.found || !hover.point || hover.point.length < 2 || !hover.rows) return null;
  const rows = Array.isArray(hover.rows) ? hover.rows : [hover.rows];
  if (rows.length === 0) return null;
  return {
    point: [hover.point[0], hover.point[1]],
    rows,
    fontName: hover.fontName || 'Helvetica',
    fontSize: hover.fontSize && hover.fontSize > 0 ? hover.fontSize : 10,
    axesHandle: hover.axesHandle,
  };
}
//=============================================================================
// Asks the engine for the tip under the pointer, one request at a time, the latest
// position winning. A cleared tracker drops the answers still on their way.
export function createHoverTipTracker(
  ask: (x: number, y: number) => Promise<HoverTip | null>,
  show: (tip: HoverTip | null) => void
): { move: (x: number, y: number) => void; clear: () => void } {
  let pending: { x: number; y: number } | null = null;
  let inFlight = false;
  let generation = 0;
  const flush = () => {
    if (inFlight || !pending) return;
    const next = pending;
    pending = null;
    inFlight = true;
    const ticket = generation;
    ask(next.x, next.y)
      .then((tip) => {
        if (ticket === generation) show(tip);
      })
      .catch(() => {
        if (ticket === generation) show(null);
      })
      .finally(() => {
        inFlight = false;
        flush();
      });
  };
  return {
    move: (x, y) => {
      pending = { x, y };
      flush();
    },
    clear: () => {
      generation++;
      pending = null;
      show(null);
    },
  };
}
//=============================================================================
// Colors and lengths of a pinned data tip, as the engine draws it.
const EDGE_COLOR = 'rgb(125, 125, 125)';
const LABEL_COLOR = 'rgb(64, 64, 64)';
const VALUE_COLOR = 'rgb(22, 86, 167)';
const MARKER_COLOR = 'rgb(38, 38, 38)';
const MARKER_RING_COLOR = 'rgb(228, 228, 197)';
const MARKER_RADIUS = 2.5;
const CORNER_GAP = 1;
const ROW_HEIGHT = 1.25;
const PAD_Y = 6.5;
const PAD_X = 4;
const PAD_X_FONT = 0.3;
const LABEL_GAP_FONT = 0.55;
//=============================================================================
let measureContext: CanvasRenderingContext2D | null | undefined;
function textWidth(text: string, font: string, fontPixels: number): number {
  if (measureContext === undefined) {
    try {
      measureContext = document.createElement('canvas').getContext('2d');
    } catch {
      measureContext = null;
    }
  }
  if (!measureContext) return text.length * 0.6 * fontPixels;
  measureContext.font = font;
  return measureContext.measureText(text).width;
}
//=============================================================================
export interface HoverTipLayout {
  // the point and the box, in figure pixels from the top-left corner
  x: number;
  y: number;
  left: number;
  top: number;
  width: number;
  height: number;
  rowHeight: number;
  padX: number;
  gap: number;
  fontPixels: number;
  east: boolean;
  labelWidths: number[];
}
// The box goes north-east of the point and turns toward the inside of the axes when it
// would leave them, as a pinned tip with an automatic location.
export function layoutHoverTip(
  tip: HoverTip,
  figure: { width: number; height: number },
  axesRect?: [number, number, number, number],
  measure: (text: string, font: string, fontPixels: number) => number = textWidth
): HoverTipLayout {
  const fontPixels = (tip.fontSize * 96) / 72;
  const family = `${fontPixels}px ${canonicalFigureFontFamily(tip.fontName)}`;
  const gap = LABEL_GAP_FONT * fontPixels;
  const labelWidths = tip.rows.map((row) =>
    row.label ? measure(row.label, family, fontPixels) + gap : 0
  );
  const rowsWidth = Math.max(
    0,
    ...tip.rows.map((row, k) => labelWidths[k] + measure(row.value, `bold ${family}`, fontPixels))
  );
  const rowHeight = ROW_HEIGHT * fontPixels;
  const padX = PAD_X + PAD_X_FONT * fontPixels;
  const width = 2 * padX + rowsWidth;
  const height = 2 * PAD_Y + rowHeight * tip.rows.length;
  const x = Math.floor(tip.point[0] * figure.width) + 0.5;
  const y = Math.floor(tip.point[1] * figure.height) + 0.5;
  const rect = axesRect ?? [0, 0, 1, 1];
  const boxLeft = rect[0] * figure.width;
  const boxTop = rect[1] * figure.height;
  const boxRight = boxLeft + rect[2] * figure.width;
  const boxBottom = boxTop + rect[3] * figure.height;
  const fitsRight = x + width <= boxRight + 0.5;
  const fitsLeft = x - width >= boxLeft - 0.5;
  const fitsUp = y - height >= boxTop - 0.5;
  const fitsDown = y + height <= boxBottom + 0.5;
  const east = fitsRight || !fitsLeft;
  const north = fitsUp || !fitsDown;
  return {
    x,
    y,
    left: east ? x + CORNER_GAP : x - CORNER_GAP - width,
    top: north ? y - CORNER_GAP - height : y + CORNER_GAP,
    width,
    height,
    rowHeight,
    padX,
    gap,
    fontPixels,
    east,
    labelWidths,
  };
}
//=============================================================================
export function HoverTipOverlay({
  tip,
  figure,
  axesRect,
}: {
  tip: HoverTip;
  figure: { width: number; height: number };
  axesRect?: [number, number, number, number];
}): JSX.Element {
  const layout = layoutHoverTip(tip, figure, axesRect);
  const fontFamily = canonicalFigureFontFamily(tip.fontName);
  return (
    <div
      className="figure-hover-tip"
      aria-hidden="true"
      style={{ position: 'absolute', left: 0, top: 0, pointerEvents: 'none', zIndex: 5 }}
    >
      <div
        style={{
          position: 'absolute',
          left: layout.left,
          top: layout.top,
          width: layout.width,
          height: layout.height,
          boxSizing: 'border-box',
          background: '#ffffff',
          border: `1px solid ${EDGE_COLOR}`,
          padding: `${PAD_Y - 1}px ${layout.padX - 1}px`,
          fontFamily,
          fontSize: layout.fontPixels,
          lineHeight: `${layout.rowHeight}px`,
          whiteSpace: 'pre',
          textAlign: layout.east ? 'left' : 'right',
        }}
      >
        {tip.rows.map((row, k) => (
          <div key={k}>
            {row.label ? (
              <span
                style={{
                  color: LABEL_COLOR,
                  display: 'inline-block',
                  width: layout.labelWidths[k],
                }}
              >
                {row.label}
              </span>
            ) : null}
            <span style={{ color: VALUE_COLOR, fontWeight: 'bold' }}>{row.value}</span>
          </div>
        ))}
      </div>
      <div
        style={{
          position: 'absolute',
          left: layout.x - MARKER_RADIUS - 1,
          top: layout.y - MARKER_RADIUS - 1,
          width: 2 * (MARKER_RADIUS + 1),
          height: 2 * (MARKER_RADIUS + 1),
          borderRadius: '50%',
          background: MARKER_RING_COLOR,
        }}
      />
      <div
        style={{
          position: 'absolute',
          left: layout.x - MARKER_RADIUS,
          top: layout.y - MARKER_RADIUS,
          width: 2 * MARKER_RADIUS,
          height: 2 * MARKER_RADIUS,
          borderRadius: '50%',
          background: MARKER_COLOR,
        }}
      />
    </div>
  );
}
//=============================================================================
