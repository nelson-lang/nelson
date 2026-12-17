//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { DrawPrimitive, TreeNode, UIControl, UIMathLayout } from '../rpc/types';
import { canonicalFigureFontFamily, figureFontKey, svgFigureFontStyle } from '../figureFonts';
import { controlHtmlPlainText } from './controlHtml';
import { buttonIconUrl } from './buttonIcon';
import { tableCheckBoxOffset, tableCheckBoxSvg } from './tableCheckBox';
import { buttonLabelAnchor } from './buttonLabelPlacement';
import {
  autoTicks,
  dialFraction,
  dialPoint,
  withinLimits,
  FRAME_COLOR,
  GAUGE_NEEDLE,
  KNOB_POINTER,
  DISCRETE_POINTER,
  TICK_COLOR,
  TRACK_COLOR,
} from './uiScaleGeometry';
import { switchFaceSvg, type SwitchKind } from './switchFace';
import {
  decodeMarkerBatch,
  decodePointPairs,
  decodeRectBatch,
  markerGeometry,
} from './figureMarkers';
//=============================================================================
// Serialize a figure's display list (the same 2D primitives FigureCanvas
// replays, produced by the Qt-faithful RenderWeb projection) plus its
// uicontrols to a standalone SVG. This gives a vector export equivalent to the
// Qt desktop's "export SVG", entirely client-side (no server round-trip, no
// Qt). uicontrols, which are interactive HTML overlays at run time, are drawn
// as static SVG so the exported picture matches what is on screen.
const escapeXml = (s: string): string =>
  s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
const textAnchor = (align: 'left' | 'center' | 'right'): string =>
  align === 'center' ? 'middle' : align === 'right' ? 'end' : 'start';
function primitiveToSvg(p: DrawPrimitive): string {
  switch (p.kind) {
    case 'rect':
      return `<rect x="${p.x}" y="${p.y}" width="${p.w}" height="${p.h}" fill="${p.fill}"/>`;
    case 'line': {
      const dash = p.dash && p.dash.length ? ` stroke-dasharray="${p.dash.join(',')}"` : '';
      return (
        `<line x1="${p.x1}" y1="${p.y1}" x2="${p.x2}" y2="${p.y2}" ` +
        `stroke="${p.stroke}" stroke-width="${p.width}"${dash}/>`
      );
    }
    case 'segments': {
      const points = decodePointPairs(p.pointsB64, p.count);
      const dash = p.dash && p.dash.length ? ` stroke-dasharray="${p.dash.join(',')}"` : '';
      let out = '';
      for (let i = 0; i + 1 < points.length; i += 2) {
        const a = points[i];
        const b = points[i + 1];
        out +=
          `<line x1="${a[0]}" y1="${a[1]}" x2="${b[0]}" y2="${b[1]}" ` +
          `stroke="${p.stroke}" stroke-width="${p.width}"${dash}/>`;
      }
      return out;
    }
    case 'polyline': {
      const pts = decodePointPairs(p.pointsB64, p.count)
        .map(([x, y]) => `${x},${y}`)
        .join(' ');
      const dash = p.dash && p.dash.length ? ` stroke-dasharray="${p.dash.join(',')}"` : '';
      return (
        `<polyline points="${pts}" fill="none" stroke="${p.stroke}" ` +
        `stroke-width="${p.width}"${dash}/>`
      );
    }
    case 'polygon': {
      const pts = decodePointPairs(p.pointsB64, p.count)
        .map(([x, y]) => `${x},${y}`)
        .join(' ');
      const stroke = p.stroke ? ` stroke="${p.stroke}" stroke-width="${p.width ?? 1}"` : '';
      return `<polygon points="${pts}" fill="${p.fill}" fill-rule="evenodd"${stroke}/>`;
    }
    case 'image':
      return (
        `<image x="${p.x}" y="${p.y}" width="${p.w}" height="${p.h}" ` +
        `preserveAspectRatio="none" href="${p.image}"/>`
      );
    case 'text': {
      const attrs =
        `fill="${p.color}" font-size="${p.size}" font-family="${canonicalFigureFontFamily(p.font)}"` +
        `${p.bold ? ' font-weight="bold"' : ''}${p.italic ? ' font-style="italic"' : ''} ` +
        `text-anchor="${textAnchor(p.align)}"`;
      if (p.rotation) {
        return (
          `<text x="0" y="0" ${attrs} ` +
          `transform="translate(${p.x},${p.y}) rotate(${-p.rotation})">${escapeXml(p.text)}</text>`
        );
      }
      return `<text x="${p.x}" y="${p.y}" ${attrs}>${escapeXml(p.text)}</text>`;
    }
    case 'points': {
      // Marker batch -> one SVG shape per point (see figureMarkers for the packing
      // and geometry). SVG export favours fidelity over payload size.
      const points = decodeMarkerBatch(p.data, p.count, p.hasFace, p.hasEdge);
      if (!points) {
        return '';
      }
      const ew = p.edgeWidth || 1;
      let out = '';
      for (const pt of points) {
        if (pt.r <= 0) continue;
        const fillAttr = pt.fill ? `fill="${pt.fill}"` : 'fill="none"';
        const strokeAttr = pt.edge ? ` stroke="${pt.edge}" stroke-width="${ew}"` : '';
        const geom = markerGeometry(p.shape, pt.x, pt.y, pt.r);
        if (geom.kind === 'disc') {
          out += `<circle cx="${pt.x}" cy="${pt.y}" r="${pt.r}" ${fillAttr}${strokeAttr}/>`;
        } else if (geom.kind === 'polygon') {
          const pts = geom.points.map(([x, y]) => `${x},${y}`).join(' ');
          out += `<polygon points="${pts}" ${fillAttr}${strokeAttr}/>`;
        } else {
          const color = pt.edge ?? pt.fill ?? '#000';
          for (const s of geom.segments) {
            out +=
              `<line x1="${s[0]}" y1="${s[1]}" x2="${s[2]}" y2="${s[3]}" ` +
              `stroke="${color}" stroke-width="${ew}"/>`;
          }
        }
      }
      return out;
    }
    case 'rects': {
      // Rectangle batch (bar/histogram) -> one <rect> per bar, shared fill/outline.
      const rects = decodeRectBatch(p.data, p.count);
      if (!rects) {
        return '';
      }
      const fillAttr = p.fill ? `fill="${p.fill}"` : 'fill="none"';
      const dash = p.dash && p.dash.length ? ` stroke-dasharray="${p.dash.join(',')}"` : '';
      const strokeAttr = p.stroke
        ? ` stroke="${p.stroke}" stroke-width="${p.width || 1}"${dash}`
        : '';
      let out = '';
      for (const [x, y, w, h] of rects) {
        out += `<rect x="${x}" y="${y}" width="${w}" height="${h}" ${fillAttr}${strokeAttr}/>`;
      }
      return out;
    }
    case 'clip':
    case 'clipSave':
    case 'clipRestore':
    // SVG keeps the order of the list: what follows a topLayer mark is already on top
    case 'topLayer':
      // SVG export is unclipped for now (would need <clipPath> grouping); the
      // on-screen canvas honours the clip. Skip the markers here.
      return '';
  }
}
//=============================================================================
// Font of a control label: FontSize, FontName, FontWeight and FontAngle.
function controlFont(c: UIControl, size: number): string {
  return (
    `font-size="${size}" font-family="${escapeXml(canonicalFigureFontFamily(c.fontFamily))}"` +
    `${c.bold ? ' font-weight="bold"' : ''}${c.italic ? ' font-style="italic"' : ''}`
  );
}
//=============================================================================
// Value is a 1-based index into the items of a menu or a list: 0 when out of range.
function selectedItemIndex(c: UIControl): number {
  const count = c.items?.length ?? 0;
  return c.value >= 1 && c.value <= count ? Math.floor(c.value) - 1 : 0;
}
//=============================================================================
// A filled triangle pointing up or down, centred on (cx, cy).
function arrowToSvg(
  cx: number,
  cy: number,
  halfW: number,
  halfH: number,
  direction: 'up' | 'down',
  fill: string
): string {
  const base = direction === 'down' ? cy - halfH : cy + halfH;
  const tip = direction === 'down' ? cy + halfH : cy - halfH;
  return (
    `<polygon points="${cx - halfW},${base} ${cx + halfW},${base} ${cx},${tip}" ` +
    `fill="${fill}"/>`
  );
}
//=============================================================================
// Width of each data column of a table: the fixed ones as given, the others share the rest.
function tableColumnWidths(
  widths: Array<number | null>,
  columnCount: number,
  dataWidth: number
): number[] {
  const fixed = Array.from({ length: columnCount }, (_, i) => {
    const width = widths[i];
    return typeof width === 'number' && Number.isFinite(width) && width > 0 ? width : 0;
  });
  const autoCount = fixed.filter((width) => width === 0).length;
  if (autoCount === columnCount) {
    return fixed.map(() => dataWidth / columnCount);
  }
  const remaining = Math.max(0, dataWidth - fixed.reduce((sum, width) => sum + width, 0));
  const autoWidth = remaining > 0 ? remaining / autoCount : 76;
  return fixed.map((width) => (width > 0 ? width : autoWidth));
}
//=============================================================================
// A table uses the same resolved geometry and cell styles as the interactive control.
function tableToSvg(c: UIControl, columnCount: number, font: string): string {
  const { x, y, w, h, data } = c;
  if (w <= 2 || h <= 2) return '';
  const columns = data?.columns ?? [];
  const rows = data?.rows ?? [];
  const headerHeight = columns.length ? (data?.headerHeight ?? 22) : 0;
  const rowHeight = data?.rowHeight ?? 22;
  const gutterWidth = data?.rowHeaderWidth ?? 34;
  const rowColors = data?.rowColors?.length ? data.rowColors : ['#fff'];
  const emptyColor = data?.emptyColor || c.background || rowColors[0];
  const headerColor = data?.headerColor || 'rgb(245,245,245)';
  const headerTextColor = data?.headerTextColor || 'rgb(33,33,33)';
  const rowNumberColor = data?.rowNumberColor || 'rgb(114,114,114)';
  const widths = tableColumnWidths(data?.columnWidths ?? [], columnCount, w - 1 - gutterWidth);
  const fillsWidth = gutterWidth + widths.reduce((sum, width) => sum + width, 0) >= w - 1;
  const grid = 'rgb(125,125,125)';
  const headerFont = 'font-size="12" font-family="Liberation Sans, sans-serif"';
  const rect = (left: number, top: number, width: number, height: number, fill: string) =>
    `<rect x="${left}" y="${top}" width="${width}" height="${height}" fill="${fill}"/>`;
  const out = [rect(x, y, w, h, grid)];
  out.push(`<svg x="${x + 1}" y="${y + 1}" width="${w - 2}" height="${h - 2}" overflow="hidden">`);
  out.push(rect(0, 0, w - 2, h - 2, emptyColor));

  const cell = (
    left: number,
    top: number,
    width: number,
    height: number,
    rightBorder: boolean,
    label: string,
    style: { background: string; font: string; color: string; align: 'left' | 'center' | 'right' },
    check?: { checked: boolean; editable: boolean }
  ) => {
    if (width <= 0 || height <= 0 || left >= w - 2) return;
    out.push(rect(left, top, width, height, style.background));
    out.push(rect(left, top + height - 1, width, 1, grid));
    if (rightBorder) out.push(rect(left + width - 1, top, 1, height, grid));
    if (check) {
      const offset = tableCheckBoxOffset(width - Number(rightBorder), height - 1);
      out.push(
        tableCheckBoxSvg(left + offset.left, top + offset.top, check.checked, check.editable)
      );
      return;
    }
    if (label && width > 8 && height > 7) {
      const tx = style.align === 'left' ? 4 : style.align === 'right' ? width - 5 : width / 2;
      const cellX = x + 1 + left;
      const snappedX = Math.round(cellX + tx) - cellX;
      out.push(
        `<svg x="${left}" y="${top}" width="${width - Number(rightBorder)}" height="${
          height - 1
        }" overflow="hidden">` +
          `<text x="${snappedX}" y="${height / 2}" ${style.font} fill="${style.color}" ` +
          `text-anchor="${textAnchor(style.align)}" dominant-baseline="central">${escapeXml(
            label
          )}</text></svg>`
      );
    }
  };
  const drawRow = (top: number, height: number, row: number) => {
    const header = row < 0;
    const numbered = !header && (data?.numberedRows ?? true);
    const rowLabel = header ? '' : (data?.rowLabels?.[row] ?? (numbered ? String(row + 1) : ''));
    cell(0, top, gutterWidth, height, true, rowLabel, {
      background: headerColor,
      font: numbered ? headerFont : `${headerFont} font-weight="600"`,
      color: numbered ? rowNumberColor : headerTextColor,
      align: numbered ? 'center' : 'left',
    });
    let left = gutterWidth;
    for (let col = 0; col < widths.length; col++) {
      const lastColumnAtFrame = fillsWidth && col === columnCount - 1;
      const width = widths[col] - Number(lastColumnAtFrame);
      if (header) {
        cell(left, top, width, height, !lastColumnAtFrame, columns[col] ?? '', {
          background: headerColor,
          font: `${headerFont} font-weight="600"`,
          color: headerTextColor,
          align: 'left',
        });
      } else {
        const index = data?.cellStyles?.[row]?.[col];
        const look = index === undefined ? undefined : data?.styles?.[index];
        const align = look?.align === 'right' || look?.align === 'center' ? look.align : 'left';
        const cellFont = look
          ? controlFont(
              {
                ...c,
                fontFamily: look.fontFamily || c.fontFamily,
                bold: look.bold,
                italic: look.italic,
              },
              c.fontSize || 12
            )
          : font;
        const checkState = data?.checks?.[row]?.[col] ?? -1;
        cell(
          left,
          top,
          width,
          height,
          !lastColumnAtFrame,
          rows[row][col] ?? '',
          {
            background: look?.background || rowColors[row % rowColors.length],
            font: cellFont,
            color: look?.color || c.foreground || '#000',
            align,
          },
          checkState >= 0
            ? { checked: checkState === 1, editable: data?.editable?.[col] ?? false }
            : undefined
        );
      }
      left += widths[col];
    }
  };
  if (headerHeight > 0) drawRow(0, headerHeight, -1);
  for (let row = 0; row < rows.length; row++) {
    // Round the accumulated positions so every grid line lands on a pixel.
    const top = Math.round(headerHeight + row * rowHeight);
    const bottom = Math.round(headerHeight + (row + 1) * rowHeight);
    if (top >= h - 2) break;
    drawRow(top, bottom - top, row);
  }
  out.push('</svg>');
  return out.join('');
}
//=============================================================================
// Glyphs and filled shapes of a text set as math by the engine, the left of its block at
// `left` and its baseline at `baseline`.
function mathLayoutSvg(m: UIMathLayout, left: number, baseline: number, color: string): string {
  const glyphs = m.runs
    .map(
      (r) =>
        `<text x="${left + r.x}" y="${baseline - r.y}" xml:space="preserve" font-size="${
          r.size
        }" ` +
        `font-family="${escapeXml(canonicalFigureFontFamily(r.family))}"${r.bold ? ' font-weight="bold"' : ''}` +
        `${r.italic ? ' font-style="italic"' : ''} ` +
        `text-anchor="${r.centered ? 'middle' : 'start'}" fill="${escapeXml(r.color ?? color)}">` +
        `${escapeXml(r.t)}</text>`
    )
    .join('');
  const shapes = m.rules
    .map((q) => {
      const points = [0, 2, 4, 6].map((k) => `${left + q[k]},${baseline - q[k + 1]}`).join(' ');
      return `<polygon points="${points}" fill="${color}"/>`;
    })
    .join('');
  return glyphs + shapes;
}
//=============================================================================
// A static SVG rendering of a uicontrol, mirroring how FigureControls draws it.
// Exported so the live widgets (FigureControls) can reuse the exact same face as
// the SVG export; callers pass a control with x=0/y=0 to draw in local coords.
export function controlToSvg(control: UIControl): string {
  // an 'html' text is drawn as the lines its markup shows
  const c =
    control.data?.interpreter === 'html' && control.text
      ? { ...control, text: controlHtmlPlainText(control.text) }
      : control;
  const { x, y, w, h } = c;
  const cx = x + w / 2;
  const cy = y + h / 2;
  const fs = c.fontSize || 12;
  const fg = c.foreground || '#000000';
  const font = controlFont(c, fs);
  const label = (tx: number, anchor: string, txt: string, color = fg): string =>
    txt
      ? `<text x="${tx}" y="${cy}" ${font} ` +
        `text-anchor="${anchor}" dominant-baseline="central" fill="${color}">${escapeXml(
          txt
        )}</text>`
      : '';
  // A label on the baseline `ty`, for the faces that stack rows of text.
  const textAt = (tx: number, ty: number, anchor: string, txt: string): string =>
    txt
      ? `<text x="${tx}" y="${ty}" ${font} text-anchor="${anchor}" fill="${fg}">${escapeXml(
          txt
        )}</text>`
      : '';
  // The value of a numeric field in its text area from `left` to `right`, placed by
  // HorizontalAlignment (right when unset).
  const fieldValue = (left: number, right: number): string => {
    const align = c.hAlign || 'right';
    const tx = align === 'left' ? left + 6 : align === 'center' ? (left + right) / 2 : right - 6;
    const anchor = align === 'left' ? 'start' : align === 'center' ? 'middle' : 'end';
    return label(tx, anchor, c.text);
  };

  switch (c.style) {
    case 'pushbutton':
    case 'togglebutton': {
      const pressed = c.style === 'togglebutton' && c.value >= c.max;
      const lines = c.text ? c.text.split('\n') : [];
      const lineHeight = fs * 1.2;
      const at = buttonLabelAnchor(c, lines.length, lineHeight);
      // The icon fills the button, centred with its aspect ratio kept, under the label.
      const iconUrl = buttonIconUrl(c.icon);
      const icon = iconUrl
        ? `<image x="${x}" y="${y}" width="${w}" height="${h}" ` +
          `preserveAspectRatio="xMidYMid meet" href="${iconUrl}"/>`
        : '';
      const math = c.data?.math;
      const mathLeft = (width: number) =>
        at.anchor === 'start' ? at.x : at.anchor === 'end' ? at.x - width : at.x - width / 2;
      // a text set as math is a block centered on the line of the label
      const text = math
        ? mathLayoutSvg(math, mathLeft(math.width), at.y + (math.ascent - math.descent) / 2, fg)
        : lines
            .map(
              (line, k) =>
                `<text x="${at.x}" y="${at.y + k * lineHeight}" ${font} ` +
                `text-anchor="${at.anchor}" dominant-baseline="central" ` +
                `fill="${fg}">${escapeXml(line)}</text>`
            )
            .join('');
      return (
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" rx="3" ` +
        `fill="${pressed ? '#cfcfcf' : c.background || '#e8e8e8'}" stroke="#8f8f8f"/>` +
        icon +
        text
      );
    }
    case 'text': {
      // The string is placed by HorizontalAlignment and the VerticalAlignment of a uilabel;
      // the text of a uicontrol sits at the top. Over the BackgroundColor.
      const background = c.background
        ? `<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="${c.background}"/>`
        : '';
      const math = c.data?.math;
      if (math) {
        const left =
          c.hAlign === 'left' ? x : c.hAlign === 'right' ? x + w - math.width : cx - math.width / 2;
        const baseline =
          c.vAlign === 'center'
            ? cy + (math.ascent - math.descent) / 2
            : c.vAlign === 'bottom'
              ? y + h - math.descent
              : y + math.ascent;
        return background + mathLayoutSvg(math, left, baseline, fg);
      }
      const tx = c.hAlign === 'left' ? x + 2 : c.hAlign === 'right' ? x + w - 2 : cx;
      const anchor = c.hAlign === 'left' ? 'start' : c.hAlign === 'right' ? 'end' : 'middle';
      const lines = (c.text || c.items?.[0] || '').split('\n');
      const block = lines.length * fs * 1.2;
      const top =
        c.vAlign === 'center' ? cy - block / 2 : c.vAlign === 'bottom' ? y + h - block : y;
      return (
        background +
        lines.map((ln, k) => textAt(tx, top + fs * (0.95 + k * 1.2), anchor, ln)).join('')
      );
    }
    case 'spinner': {
      // uispinner: its value placed by HorizontalAlignment, left of an up/down stepper column
      const stepperW = Math.min(18, w * 0.3);
      const sx = x + w - stepperW;
      const midY = y + h / 2;
      const acx = sx + stepperW / 2;
      return (
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="#ffffff" stroke="#8f8f8f"/>` +
        fieldValue(x, sx) +
        `<line x1="${sx}" y1="${y + 2}" x2="${sx}" y2="${y + h - 2}" stroke="rgb(200,200,200)"/>` +
        `<line x1="${sx}" y1="${midY}" x2="${x + w}" y2="${midY}" stroke="rgb(200,200,200)"/>` +
        `<polygon points="${acx - 4},${y + h * 0.33} ${acx + 4},${y + h * 0.33} ${acx},${
          y + h * 0.19
        }" fill="rgb(110,110,110)"/>` +
        `<polygon points="${acx - 4},${y + h * 0.67} ${acx + 4},${y + h * 0.67} ${acx},${
          y + h * 0.81
        }" fill="rgb(110,110,110)"/>`
      );
    }
    case 'numeric': {
      // numeric uieditfield: its value placed by HorizontalAlignment, no steppers
      return (
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="#ffffff" stroke="#8f8f8f"/>` +
        fieldValue(x, x + w)
      );
    }
    case 'edit':
    case 'date': {
      const box =
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" rx="3" fill="#ffffff" ` +
        `stroke="rgb(170,170,170)"/>`;
      // A multi-line uitextarea Value lays out top-down; a single line is centred.
      if (c.text && c.text.includes('\n')) {
        const lineHeight = fs * 1.35;
        const lines = c.text
          .split('\n')
          .filter((_, k) => k === 0 || y + 4 + fs + k * lineHeight <= y + h)
          .map((ln, k) => textAt(x + 6, y + 4 + fs + k * lineHeight, 'start', ln))
          .join('');
        return box + lines;
      }
      return box + label(x + 6, 'start', c.text);
    }
    case 'checkbox': {
      const bs = Math.max(4, Math.min(h - 2, 14));
      const bx = x + 1;
      const by = cy - bs / 2;
      const check =
        c.value >= c.max
          ? `<path d="M${bx + 2},${by + bs * 0.55} L${bx + bs * 0.4},${by + bs * 0.82} ` +
            `L${bx + bs - 2},${by + bs * 0.18}" fill="none" stroke="#333333" stroke-width="2"/>`
          : '';
      return (
        `<rect x="${bx}" y="${by}" width="${bs}" height="${bs}" fill="#ffffff" stroke="#666666"/>` +
        check +
        label(bx + bs + 4, 'start', c.text)
      );
    }
    case 'radiobutton': {
      const r = Math.min(h - 2, 14) / 2;
      const rx = x + 1 + r;
      const dot =
        c.value >= c.max ? `<circle cx="${rx}" cy="${cy}" r="${r * 0.5}" fill="#333333"/>` : '';
      const math = c.data?.math;
      return (
        `<circle cx="${rx}" cy="${cy}" r="${r}" fill="#ffffff" stroke="#666666"/>` +
        dot +
        (math
          ? mathLayoutSvg(math, rx + r + 4, cy + (math.ascent - math.descent) / 2, fg)
          : label(rx + r + 4, 'start', c.text))
      );
    }
    case 'slider': {
      const major = c.data?.major ?? [];
      const minor = c.data?.minor ?? [];
      const labels = c.data?.labels ?? [];
      const vertical = c.data?.vertical ?? false;
      const range = c.data?.range;
      const frac = (v: number): number => dialFraction(v, c.min, c.max);
      const out: string[] = [];
      const line = (
        x1: number,
        y1: number,
        x2: number,
        y2: number,
        s: string,
        wd: number
      ): string =>
        `<line x1="${x1}" y1="${y1}" x2="${x2}" y2="${y2}" stroke="${s}" stroke-width="${wd}"/>`;
      const thumb = (tx: number, ty: number): string =>
        `<rect x="${tx - 5}" y="${ty - 4}" width="10" height="8" fill="rgb(240,240,240)" ` +
        `stroke="rgb(100,100,100)"/>`;
      if (vertical) {
        const vx = x + 2;
        const posY = (v: number): number => y + (1 - frac(v)) * h;
        out.push(line(vx, y, vx, y + h, TRACK_COLOR, 3));
        if (range) out.push(line(vx, posY(range[0]), vx, posY(range[1]), TRACK_COLOR, 3));
        for (const t of minor) {
          if (withinLimits(t, c.min, c.max))
            out.push(line(vx + 4, posY(t), vx + 7, posY(t), TRACK_COLOR, 1));
        }
        major.forEach((t, k) => {
          if (!withinLimits(t, c.min, c.max)) return;
          const yy = posY(t);
          out.push(line(vx + 4, yy, vx + 10, yy, TRACK_COLOR, 1));
          if (k < labels.length) {
            out.push(
              `<text x="${vx + 12 + fs}" y="${yy + fs * 0.35}" font-size="${fs}" ` +
                `font-family="Liberation Sans, sans-serif" fill="${fg}">${escapeXml(labels[k])}</text>`
            );
          }
        });
        if (range) {
          out.push(thumb(vx, posY(range[0])));
          out.push(thumb(vx, posY(range[1])));
        } else {
          out.push(thumb(vx, posY(c.value)));
        }
        return out.join('');
      }
      const trackY = y - 10;
      const posX = (v: number): number => x + frac(v) * w;
      out.push(line(x, trackY, x + w, trackY, TRACK_COLOR, 3));
      if (range) {
        out.push(
          line(
            posX(Math.min(range[0], range[1])),
            trackY,
            posX(Math.max(range[0], range[1])),
            trackY,
            TRACK_COLOR,
            3
          )
        );
      }
      for (const t of minor) {
        if (!withinLimits(t, c.min, c.max)) continue;
        const xx = posX(t);
        out.push(line(xx, trackY + 4, xx, trackY + 7, TRACK_COLOR, 1));
      }
      major.forEach((t, k) => {
        if (!withinLimits(t, c.min, c.max)) return;
        const xx = posX(t);
        out.push(line(xx, trackY + 4, xx, trackY + 10, TRACK_COLOR, 1));
        if (k < labels.length) {
          out.push(
            `<text x="${xx}" y="${trackY + 11 + fs * 0.9}" font-size="${fs}" ` +
              `font-family="Liberation Sans, sans-serif" text-anchor="middle" fill="${fg}">${escapeXml(
                labels[k]
              )}</text>`
          );
        }
      });
      if (range) {
        out.push(thumb(posX(range[0]), trackY));
        out.push(thumb(posX(range[1]), trackY));
      } else {
        out.push(thumb(posX(c.value), trackY));
      }
      return out.join('');
    }
    case 'popupmenu': {
      // The selected entry, then a separator and the drop-down arrow, sized on the height.
      const entry = c.items?.length ? c.items[selectedItemIndex(c)] : c.text;
      const arrowW = Math.max(7, Math.min(h * 0.22, 10));
      const acx = x + w - arrowW * 0.5 - 9;
      const sepX = acx - arrowW * 0.5 - 6;
      return (
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" rx="${Math.min(6, h * 0.28)}" ` +
        `fill="#ffffff" stroke="rgb(170,170,170)"/>` +
        textAt(x + 8, cy + fs * 0.35, 'start', entry) +
        `<line x1="${sepX}" y1="${y + 3}" x2="${sepX}" y2="${y + h - 3}" ` +
        `stroke="rgb(200,200,200)"/>` +
        arrowToSvg(acx, cy, arrowW * 0.5, arrowW * 0.32, 'down', 'rgb(110,110,110)')
      );
    }
    case 'listbox': {
      const out: string[] = [
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" rx="2" fill="#ffffff" ` +
          `stroke="rgb(170,170,170)"/>`,
      ];
      const items = c.items ?? [];
      if (items.length === 0) return out[0];
      const rowH = Math.max(fs + 6, 16);
      const maxVisible = Math.max(1, Math.floor(h / rowH));
      const overflow = items.length > maxVisible;
      const scrollbarW = overflow ? 12 : 0;
      const sel = selectedItemIndex(c);
      // Every entry of a multiple selection is highlighted; the first one is kept in view.
      const picked = c.data?.selected?.length ? c.data.selected.map((i) => i - 1) : [sel];
      const first = overflow && sel >= maxVisible ? sel - maxVisible + 1 : 0;
      for (let row = 0; row < maxVisible && first + row < items.length; row++) {
        const ry = y + row * rowH;
        if (picked.includes(first + row)) {
          out.push(
            `<rect x="${x + 1}" y="${ry}" width="${Math.max(0, w - 2 - scrollbarW)}" ` +
              `height="${rowH}" fill="rgb(200,200,200)"/>`
          );
        }
        out.push(textAt(x + 6, ry + rowH / 2 + fs * 0.35, 'start', items[first + row]));
      }
      if (!overflow) return out.join('');
      // A scrollbar tells that entries are out of view: its thumb follows the first row.
      const sbx = x + w - scrollbarW;
      const scx = sbx + scrollbarW / 2;
      const buttonH = Math.min(scrollbarW, h * 0.2);
      const trackH = h - 2 * buttonH;
      const thumbH = Math.max(rowH, (trackH * maxVisible) / items.length);
      const thumbY =
        y + buttonH + (Math.max(0, trackH - thumbH) * first) / (items.length - maxVisible);
      const arrowW = scrollbarW * 0.28;
      const arrowH = scrollbarW * 0.22;
      out.push(
        `<rect x="${sbx}" y="${y}" width="${scrollbarW}" height="${h}" fill="rgb(240,240,240)"/>` +
          arrowToSvg(scx, y + buttonH * 0.55, arrowW, arrowH, 'up', 'rgb(120,120,120)') +
          arrowToSvg(scx, y + h - buttonH * 0.55, arrowW, arrowH, 'down', 'rgb(120,120,120)') +
          `<rect x="${sbx + 2}" y="${thumbY + 1}" width="${scrollbarW - 4}" ` +
          `height="${Math.max(0, thumbH - 2)}" fill="rgb(190,190,190)"/>`
      );
      return out.join('');
    }
    case 'table': {
      const columnCount = Math.max(
        c.data?.columns?.length ?? 0,
        ...(c.data?.rows ?? []).map((row) => row.length)
      );
      // A table without any column keeps the plain box below.
      if (columnCount > 0) return tableToSvg(c, columnCount, font);
      return (
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="#ffffff" stroke="#b0b0b0"/>` +
        label(x + 4, 'start', c.text)
      );
    }
    case 'knob': {
      const major = c.data?.major ?? [];
      const minor = c.data?.minor ?? [];
      const labels = c.data?.labels ?? [];
      const frac = (v: number): number => dialFraction(v, c.min, c.max);
      const out: string[] = [];
      const line = (
        x1: number,
        y1: number,
        x2: number,
        y2: number,
        s: string,
        wd: number
      ): string =>
        `<line x1="${x1}" y1="${y1}" x2="${x2}" y2="${y2}" stroke="${s}" stroke-width="${wd}"/>`;
      const centered = (lx: number, ly: number, txt: string): string =>
        `<text x="${lx}" y="${ly + fs * 0.35}" font-size="${fs}" font-family="Liberation Sans, sans-serif" ` +
        `text-anchor="middle" fill="${fg}">${escapeXml(txt)}</text>`;
      if (c.data?.discrete) {
        // Qt expands the paint area around the authored knob face by 60 pixels.
        const outerR = Math.min(w, h) / 2 + 60 - 62;
        if (outerR <= 0) return '';
        const labelR = outerR + 35;
        const items = c.items ?? [];
        const count = Math.max(1, items.length);
        const itemIndex = Math.min(count - 1, Math.max(0, Math.round(c.value) - 1));
        out.push(
          `<circle cx="${cx}" cy="${cy}" r="${outerR}" fill="rgb(202,202,202)" stroke="rgb(80,80,80)"/>`
        );
        const activeAngle = 180 - (count > 1 ? itemIndex / (count - 1) : 0) * 180;
        const [asx, asy] = dialPoint(cx, cy, outerR, activeAngle);
        const [aex, aey] = dialPoint(cx, cy, outerR, activeAngle + 180);
        const [nxp, nyp] = dialPoint(0, 0, 10, activeAngle + 90);
        const band = `${asx + nxp},${asy + nyp} ${asx - nxp},${asy - nyp} ${aex - nxp},${
          aey - nyp
        } ${aex + nxp},${aey + nyp}`;
        out.push(`<polygon points="${band}" fill="rgb(238,238,238)" stroke="rgb(110,110,110)"/>`);
        for (let k = 0; k < count; k++) {
          const ang = 180 - (count > 1 ? k / (count - 1) : 0) * 180;
          const [dx, dy] = dialPoint(cx, cy, outerR + 13, ang);
          out.push(`<circle cx="${dx}" cy="${dy}" r="3.5" fill="${fg}"/>`);
          if (k < items.length) {
            const [lx, ly] = dialPoint(cx, cy, labelR + 2, ang);
            out.push(centered(lx, ly, items[k]));
          }
        }
        const [sx, sy] = dialPoint(cx, cy, outerR * 0.32, activeAngle);
        const [tx, ty] = dialPoint(cx, cy, outerR - 9, activeAngle);
        out.push(line(sx, sy, tx, ty, DISCRETE_POINTER, 3));
        return out.join('');
      }
      // The authored Position describes the face; ticks paint into a 38px margin.
      // the face fills the authored position, less a pixel; below 60 pixels the tick ring
      // tightens with the size
      const ring = Math.min(1, Math.min(w, h) / 60);
      const outerR = Math.min(w, h) / 2 + 14 * ring;
      const faceR = Math.min(w, h) / 2 - 1;
      if (faceR <= 0) return '';
      const minors = minor.length ? minor : autoTicks(c.min, c.max, 40);
      for (const t of minors) {
        if (!withinLimits(t, c.min, c.max)) continue;
        const ang = 225 - frac(t) * 270;
        const [ox, oy] = dialPoint(cx, cy, outerR, ang);
        const [ix, iy] = dialPoint(cx, cy, outerR - 7 * ring, ang);
        out.push(line(ox, oy, ix, iy, fg, 1));
      }
      major.forEach((t, k) => {
        if (!withinLimits(t, c.min, c.max)) return;
        const ang = 225 - frac(t) * 270;
        const [ox, oy] = dialPoint(cx, cy, outerR, ang);
        const [ix, iy] = dialPoint(cx, cy, outerR - 12 * ring, ang);
        out.push(line(ox, oy, ix, iy, fg, 2));
        if (k < labels.length) {
          const [lx, ly] = dialPoint(cx, cy, outerR + 9 * ring, ang);
          out.push(centered(lx, ly, labels[k]));
        }
      });
      out.push(
        `<circle cx="${cx}" cy="${cy}" r="${faceR}" fill="rgb(191,191,191)" stroke="rgb(133,133,133)"/>`
      );
      const innerR = faceR * 0.62;
      out.push(
        `<circle cx="${cx}" cy="${cy}" r="${innerR}" fill="rgb(230,230,230)" stroke="rgb(133,133,133)"/>`
      );
      const ang = 225 - frac(c.value) * 270;
      const [tx, ty] = dialPoint(cx, cy, faceR + 5, ang);
      const [lx2, ly2] = dialPoint(cx, cy, innerR - 2, ang - 8);
      const [rx2, ry2] = dialPoint(cx, cy, innerR - 2, ang + 8);
      out.push(
        `<polygon points="${tx},${ty} ${lx2},${ly2} ${rx2},${ry2}" fill="${KNOB_POINTER}"/>`
      );
      return out.join('');
    }
    case 'gauge': {
      const shape = c.data?.shape ?? 'circular';
      const major = c.data?.major ?? [];
      const minor = c.data?.minor ?? [];
      const labels = c.data?.labels ?? [];
      const vertical = c.data?.vertical ?? false;
      const bg = c.background || '#ffffff';
      const frac = (v: number): number => dialFraction(v, c.min, c.max);
      const out: string[] = [];
      const line = (
        x1: number,
        y1: number,
        x2: number,
        y2: number,
        s: string,
        wd: number
      ): string =>
        `<line x1="${x1}" y1="${y1}" x2="${x2}" y2="${y2}" stroke="${s}" stroke-width="${wd}"/>`;
      if (shape === 'linear') {
        out.push(
          `<rect x="${x + 1}" y="${y + 1}" width="${w - 2}" height="${h - 2}" fill="${bg}" ` +
            `stroke="${FRAME_COLOR}"/>`
        );
        const minors = minor.length ? minor : autoTicks(c.min, c.max, 25);
        if (vertical) {
          const vx = x + w / 2;
          const top = y + 8;
          const bottom = y + h - 8;
          for (const t of minors) {
            if (!withinLimits(t, c.min, c.max)) continue;
            const yy = bottom - (bottom - top) * frac(t);
            out.push(line(vx - 4, yy, vx - 1, yy, FRAME_COLOR, 1));
          }
          major.forEach((t, k) => {
            if (!withinLimits(t, c.min, c.max)) return;
            const yy = bottom - (bottom - top) * frac(t);
            out.push(line(vx - 8, yy, vx - 1, yy, FRAME_COLOR, 1));
            if (k < labels.length) {
              out.push(
                `<text x="${vx + 2 + fs}" y="${yy + fs * 0.35}" font-size="${fs}" ` +
                  `font-family="Liberation Sans, sans-serif" fill="${FRAME_COLOR}">${escapeXml(labels[k])}</text>`
              );
            }
          });
          const yv = bottom - (bottom - top) * frac(c.value);
          out.push(line(vx - 12, yv, vx + 12, yv, GAUGE_NEEDLE, 2));
        } else {
          const left = x + 8;
          const right = x + w - 8;
          const baseline = y + 11;
          for (const t of minors) {
            if (!withinLimits(t, c.min, c.max)) continue;
            const xx = left + (right - left) * frac(t);
            out.push(line(xx, baseline, xx, baseline + 4, FRAME_COLOR, 1));
          }
          major.forEach((t, k) => {
            if (!withinLimits(t, c.min, c.max)) return;
            const xx = left + (right - left) * frac(t);
            out.push(line(xx, baseline, xx, baseline + 8, FRAME_COLOR, 1));
            if (k < labels.length) {
              out.push(
                `<text x="${xx}" y="${baseline + 8 + fs * 0.9}" font-size="${fs}" ` +
                  `font-family="Liberation Sans, sans-serif" text-anchor="middle" fill="${FRAME_COLOR}">${escapeXml(
                    labels[k]
                  )}</text>`
              );
            }
          });
          const xv = left + (right - left) * frac(c.value);
          out.push(line(xv, baseline + 5, xv, y + h - 5, GAUGE_NEEDLE, 2));
        }
        return out.join('');
      }
      let startAngle = 225;
      let sweep = -270;
      let cxg = x + w / 2;
      let cyg = y + h / 2 + 2;
      let radius = Math.min(w, h) / 2 - 8;
      let minorDiv = 25;
      if (shape === 'semicircular') {
        startAngle = 180;
        sweep = -180;
        cyg = y + h - 7;
        radius = Math.min(w / 2 - 8, h - 12);
      } else if (shape === 'ninetydegree') {
        startAngle = 180;
        sweep = -90;
        cxg = x + w - 8;
        cyg = y + h - 8;
        radius = Math.min(w - 14, h - 14);
        minorDiv = 20;
      }
      if (radius <= 0) return '';
      if (shape === 'circular') {
        out.push(
          `<circle cx="${cxg}" cy="${cyg}" r="${radius}" fill="${bg}" stroke="${FRAME_COLOR}"/>`
        );
      } else {
        const wedge = [`${cxg},${cyg}`];
        const arc: string[] = [];
        for (let i = 0; i <= 40; i++) {
          const [px, py] = dialPoint(cxg, cyg, radius, startAngle + (sweep * i) / 40);
          wedge.push(`${px},${py}`);
          arc.push(`${px},${py}`);
        }
        out.push(`<polygon points="${wedge.join(' ')}" fill="${bg}" stroke="none"/>`);
        out.push(
          `<polyline points="${arc.join(
            ' '
          )}" fill="none" stroke="${FRAME_COLOR}" stroke-width="1"/>`
        );
        const [e0x, e0y] = dialPoint(cxg, cyg, radius, startAngle);
        const [e1x, e1y] = dialPoint(cxg, cyg, radius, startAngle + sweep);
        out.push(line(cxg, cyg, e0x, e0y, FRAME_COLOR, 1));
        out.push(line(cxg, cyg, e1x, e1y, FRAME_COLOR, 1));
      }
      const minors = minor.length ? minor : autoTicks(c.min, c.max, minorDiv);
      for (const t of minors) {
        if (!withinLimits(t, c.min, c.max)) continue;
        const ang = startAngle + sweep * frac(t);
        const [ox, oy] = dialPoint(cxg, cyg, radius - 2, ang);
        const [ix, iy] = dialPoint(cxg, cyg, radius - 7, ang);
        out.push(line(ox, oy, ix, iy, TICK_COLOR, 1));
      }
      major.forEach((t, k) => {
        if (!withinLimits(t, c.min, c.max)) return;
        const ang = startAngle + sweep * frac(t);
        const [ox, oy] = dialPoint(cxg, cyg, radius - 2, ang);
        const [ix, iy] = dialPoint(cxg, cyg, radius - 12, ang);
        out.push(line(ox, oy, ix, iy, TICK_COLOR, 1));
        if (k < labels.length) {
          const [lx, ly] = dialPoint(cxg, cyg, radius - 25, ang);
          out.push(
            `<text x="${lx}" y="${ly + fs * 0.35}" font-size="${fs}" font-family="Liberation Sans, sans-serif" ` +
              `text-anchor="middle" fill="${TICK_COLOR}">${escapeXml(labels[k])}</text>`
          );
        }
      });
      const va = startAngle + sweep * frac(c.value);
      const [nx, ny] = dialPoint(cxg, cyg, radius - 24, va);
      out.push(line(cxg, cyg, nx, ny, GAUGE_NEEDLE, 2));
      return out.join('');
    }
    case 'image': {
      const src = c.data?.src || buttonIconUrl(c.icon);
      if (!src) return '';
      const ax = c.hAlign === 'left' ? 'xMin' : c.hAlign === 'right' ? 'xMax' : 'xMid';
      const ay = c.vAlign === 'top' ? 'YMin' : c.vAlign === 'bottom' ? 'YMax' : 'YMid';
      const method = c.data?.scaleMethod ?? 'fit';
      const aspect =
        method === 'stretch' ? 'none' : `${ax}${ay} ${method === 'fill' ? 'slice' : 'meet'}`;
      return (
        `<image x="${x}" y="${y}" width="${w}" height="${h}" ` +
        `href="${escapeXml(src)}" preserveAspectRatio="${aspect}"/>`
      );
    }
    case 'hyperlink': {
      // always underlined, 1 px under the baseline
      const anchor = c.hAlign === 'right' ? 'end' : c.hAlign === 'center' ? 'middle' : 'start';
      const tx = c.hAlign === 'right' ? x + w : c.hAlign === 'center' ? cx : x;
      return label(tx, anchor, c.text).replace('<text ', '<text text-decoration="underline" ');
    }
    case 'colorpicker': {
      // rounded frame, an inset swatch and the drop-down arrow
      const side = Math.max(0, h - 4);
      const ay = y + h / 2;
      const ax = x + w - 10;
      return (
        `<rect x="${x + 0.5}" y="${y + 0.5}" width="${Math.max(0, w - 1)}" ` +
        `height="${Math.max(0, h - 1)}" rx="3" fill="${c.background || '#f5f5f5'}" ` +
        `stroke="rgb(125,125,125)"/>` +
        `<rect x="${x + 3.5}" y="${y + 3.5}" width="${Math.max(0, side - 1)}" ` +
        `height="${Math.max(0, side - 1)}" fill="${
          c.text || '#ff0000'
        }" stroke="rgb(125,125,125)"/>` +
        `<path d="M${ax} ${ay - 1.5}h6l-3 3z" fill="rgb(97,97,97)"/>`
      );
    }
    case 'lamp':
      // Only the disc is painted: the corners keep the parent colour.
      return (
        `<circle cx="${cx}" cy="${cy}" r="${Math.max(0, Math.min(w, h) / 2 - 1)}" ` +
        `fill="${c.background || '#00ff00'}" stroke="#787878"/>`
      );
    case 'switch':
      return switchFaceSvg({
        kind: (c.data?.kind as SwitchKind | undefined) ?? 'slider',
        on: c.value >= 1,
        vertical: c.data?.vertical ?? false,
        x,
        y,
        w,
        h,
        fontSize: fs,
        font,
        color: c.foreground || 'rgb(33,33,33)',
        offLabel: c.items?.[0] ?? 'Off',
        onLabel: c.items?.[1] ?? 'On',
      });
    case 'frame':
      // A decorative filled, bordered rectangle (its BackgroundColor fill).
      return (
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" ` +
        `fill="${c.background || '#f5f5f5'}" stroke="${c.foreground || '#7d7d7d'}"/>`
      );
    case 'panel':
      return (
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="none" ` +
        `stroke="${c.foreground || '#7d7d7d'}"/>` +
        (c.text
          ? `<text x="${x + 8}" y="${y}" font-size="${fs}" font-family="Liberation Sans, sans-serif" ` +
            `dominant-baseline="central" fill="${fg}">${escapeXml(c.text)}</text>`
          : '')
      );
    case 'tabgroup': {
      // Only the tab bar: the page and its border are in the display list. A label is
      // as wide as its text, estimated here since nothing measures it.
      const tabs = c.items ?? [];
      const bar = c.data?.tabBarSize ?? 23;
      if (tabs.length === 0 || bar <= 0) return '';
      const location = (c.data?.tabLocation ?? 'top').toLowerCase();
      const vertical = location === 'left' || location === 'right';
      const bx = location === 'right' ? x + w - bar : x;
      const by = location === 'bottom' ? y + h - bar : y;
      const barColor = 'rgb(224,224,224)';
      // The selected label takes the colour of the page it opens.
      const selected = Math.round(c.value);
      const pageColor = c.data?.pageColor || '#ffffff';
      const out: string[] = [
        vertical
          ? `<rect x="${bx}" y="${y}" width="${bar}" height="${h}" fill="${barColor}"/>`
          : `<rect x="${x}" y="${by}" width="${w}" height="${bar}" fill="${barColor}"/>`,
      ];
      let cursor = 0;
      tabs.forEach((title, k) => {
        const extent = title.length * fs * 0.55 + 12;
        const tx = vertical ? bx : x + cursor;
        const ty = vertical ? y + cursor : by;
        const mx = tx + (vertical ? bar : extent) / 2;
        const my = ty + (vertical ? extent : bar) / 2;
        out.push(
          `<rect x="${tx}" y="${ty}" width="${vertical ? bar : extent}" ` +
            `height="${vertical ? extent : bar}" ` +
            `fill="${k + 1 === selected ? pageColor : barColor}" ` +
            `stroke="rgb(176,176,176)"/>` +
            `<text x="${mx}" y="${my}" ${font} text-anchor="middle" dominant-baseline="central" ` +
            `fill="rgb(33,33,33)"${vertical ? ` transform="rotate(-90 ${mx} ${my})"` : ''}>` +
            `${escapeXml(title)}</text>`
        );
        cursor += extent;
      });
      return out.join('');
    }
    case 'tree': {
      const out: string[] = [
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="#ffffff" stroke="#8f8f8f"/>`,
      ];
      const rowHeight = Math.max(fs + 6, 18);
      const indent = 16;
      let row = 0;
      const walk = (nodes: TreeNode[] | undefined, depth: number): void => {
        if (!nodes) return;
        for (const node of nodes) {
          const rowY = y + 4 + row * rowHeight;
          if (rowY + rowHeight > y + h) return;
          const nx = x + 6 + depth * indent;
          const ncy = rowY + rowHeight / 2;
          if (node.children && node.children.length) {
            const arrow = node.expanded
              ? `${nx},${ncy - 3} ${nx + 8},${ncy - 3} ${nx + 4},${ncy + 3}`
              : `${nx + 1},${ncy - 4} ${nx + 1},${ncy + 4} ${nx + 7},${ncy}`;
            out.push(`<polygon points="${arrow}" fill="rgb(90,90,90)"/>`);
          }
          out.push(textAt(nx + 14, ncy + fs * 0.35, 'start', node.text));
          row++;
          if (node.expanded) walk(node.children, depth + 1);
        }
      };
      walk(c.data?.nodes, 0);
      return out.join('');
    }
    default:
      // tables, tabgroups and anything else: a bordered box with its label.
      return (
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="#ffffff" stroke="#b0b0b0"/>` +
        label(x + 4, 'start', c.text)
      );
  }
}
//=============================================================================
export function displayListToSvg(
  primitives: DrawPrimitive[],
  width: number,
  height: number,
  controls: UIControl[] = []
): string {
  const out: string[] = [];
  out.push(
    `<svg xmlns="http://www.w3.org/2000/svg" width="${width}" height="${height}" ` +
      `viewBox="0 0 ${width} ${height}">`
  );
  const usedFonts = new Set<string>([figureFontKey(), figureFontKey(undefined, true)]);
  for (const p of primitives) {
    if (p.kind !== 'text') continue;
    usedFonts.add(figureFontKey(p.font, p.bold, p.italic));
  }
  for (const c of controls) {
    usedFonts.add(figureFontKey(c.fontFamily, c.bold, c.italic));
    for (const run of c.data?.math?.runs ?? []) {
      usedFonts.add(figureFontKey(run.family, run.bold, run.italic));
    }
  }
  out.push(svgFigureFontStyle(usedFonts));
  // Figures are opaque white; guarantee a non-transparent background.
  out.push(`<rect x="0" y="0" width="${width}" height="${height}" fill="#ffffff"/>`);
  for (const p of primitives) {
    out.push(primitiveToSvg(p));
  }
  for (const c of controls) {
    out.push(controlToSvg(c));
  }
  out.push('</svg>');
  return out.join('\n');
}
//=============================================================================
