//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { DrawPrimitive, TreeNode, UIControl } from '../rpc/types';
import { buttonIconUrl } from './buttonIcon';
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
  SWITCH_TRACK,
} from './uiScaleGeometry';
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
        `fill="${p.color}" font-size="${p.size}" font-family="${p.font ?? 'sans-serif'}"` +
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
      const strokeAttr = p.stroke ? ` stroke="${p.stroke}" stroke-width="${p.width || 1}"` : '';
      let out = '';
      for (const [x, y, w, h] of rects) {
        out += `<rect x="${x}" y="${y}" width="${w}" height="${h}" ${fillAttr}${strokeAttr}/>`;
      }
      return out;
    }
    case 'clip':
    case 'clipSave':
    case 'clipRestore':
      // SVG export is unclipped for now (would need <clipPath> grouping); the
      // on-screen canvas honours the clip. Skip the markers here.
      return '';
  }
}
//=============================================================================
// Font of a control label: FontSize, FontName, FontWeight and FontAngle.
function controlFont(c: UIControl, size: number): string {
  return (
    `font-size="${size}" font-family="${c.fontFamily ? escapeXml(c.fontFamily) : 'sans-serif'}"` +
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
// A table: header row, numbered gutter, grid and the text of the rows that fit.
function tableToSvg(c: UIControl, columnCount: number, font: string): string {
  const { x, y, w, h } = c;
  const columns = c.data?.columns ?? [];
  const rows = c.data?.rows ?? [];
  const fs = c.fontSize || 12;
  const border = 'rgb(143,143,143)';
  const grid = 'rgb(210,210,210)';
  const headerFill = 'rgb(242,242,242)';
  const headerHeight = Math.min(h, Math.max(fs + 8, 22));
  const rowHeight = Math.max(fs + 8, 20);
  const gutterWidth = Math.min(w * 0.5, 34);
  const dataX = x + gutterWidth;
  const widths = tableColumnWidths(
    c.data?.columnWidths ?? [],
    columnCount,
    Math.max(0, w - gutterWidth)
  );
  const visibleRows = Math.min(
    rows.length,
    Math.max(0, Math.floor((h - headerHeight) / rowHeight))
  );
  const fill = (rx: number, ry: number, rw: number, rh: number, color: string): string =>
    rw > 0 && rh > 0
      ? `<rect x="${rx}" y="${ry}" width="${rw}" height="${rh}" fill="${color}"/>`
      : '';
  const line = (x1: number, y1: number, x2: number, y2: number): string =>
    `<line x1="${x1}" y1="${y1}" x2="${x2}" y2="${y2}" stroke="${grid}"/>`;
  const text = (tx: number, ty: number, anchor: string, txt: string, color: string): string =>
    txt
      ? `<text x="${tx}" y="${ty + fs * 0.35}" ${font} text-anchor="${anchor}" ` +
        `fill="${color}">${escapeXml(txt)}</text>`
      : '';
  // A cell too small to hold text stays empty. The text starts on a whole pixel, so
  // the small glyphs of every column get the same sharp strokes.
  const cell = (left: number, top: number, cw: number, ch: number, txt: string, color: string) =>
    cw > 7 && ch > 7 ? text(Math.round(left + 5), top + ch / 2, 'start', txt, color) : '';
  const out: string[] = [
    `<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="#ffffff" stroke="${border}"/>`,
    fill(x + 0.5, y + 0.5, w - 1, headerHeight - 0.5, headerFill),
    fill(x + 0.5, y + headerHeight, gutterWidth - 0.5, h - headerHeight - 0.5, headerFill),
  ];
  // Every other row is shaded, under the grid.
  for (let r = 1; r < visibleRows; r += 2) {
    const top = y + headerHeight + r * rowHeight;
    out.push(fill(dataX + 0.5, top, x + w - dataX - 1, rowHeight, 'rgb(248,248,248)'));
  }
  out.push(line(dataX, y, dataX, y + h));
  let left = dataX;
  for (let k = 0; k < columnCount; k++) {
    out.push(cell(left, y, widths[k], headerHeight, columns[k] ?? '', border));
    left += widths[k];
    out.push(line(left, y, left, y + h));
  }
  out.push(line(x, y + headerHeight, x + w, y + headerHeight));
  for (let r = 0; r < visibleRows; r++) {
    const top = y + headerHeight + r * rowHeight;
    out.push(line(x, top + rowHeight, x + w, top + rowHeight));
    out.push(text(x + gutterWidth / 2, top + rowHeight / 2, 'middle', String(r + 1), border));
    let cellLeft = dataX;
    for (let k = 0; k < rows[r].length && k < columnCount; k++) {
      out.push(cell(cellLeft, top, widths[k], rowHeight, rows[r][k], c.foreground || '#000000'));
      cellLeft += widths[k];
    }
  }
  return out.join('');
}
//=============================================================================
// A static SVG rendering of a uicontrol, mirroring how FigureControls draws it.
// Exported so the live widgets (FigureControls) can reuse the exact same face as
// the SVG export; callers pass a control with x=0/y=0 to draw in local coords.
export function controlToSvg(c: UIControl): string {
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
      const text = lines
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
      // The string sits at the top, placed by HorizontalAlignment, over the BackgroundColor.
      const tx = c.hAlign === 'left' ? x + 2 : c.hAlign === 'right' ? x + w - 2 : cx;
      const anchor = c.hAlign === 'left' ? 'start' : c.hAlign === 'right' ? 'end' : 'middle';
      const lines = (c.text || c.items?.[0] || '').split('\n');
      return (
        (c.background
          ? `<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="${c.background}"/>`
          : '') + lines.map((ln, k) => textAt(tx, y + fs * (0.95 + k * 1.2), anchor, ln)).join('')
      );
    }
    case 'spinner': {
      // A numeric field with its value and an up/down stepper column, like the
      // Qt widget: value right-aligned against the steppers.
      const stepperW = Math.min(18, w * 0.3);
      const sx = x + w - stepperW;
      const midY = y + h / 2;
      const acx = sx + stepperW / 2;
      return (
        `<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="#ffffff" stroke="#8f8f8f"/>` +
        `<text x="${sx - 6}" y="${cy}" ${font} text-anchor="end" ` +
        `dominant-baseline="central" fill="${fg}">${escapeXml(c.text)}</text>` +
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
      return (
        `<circle cx="${rx}" cy="${cy}" r="${r}" fill="#ffffff" stroke="#666666"/>` +
        dot +
        label(rx + r + 4, 'start', c.text)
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
                `font-family="sans-serif" fill="${fg}">${escapeXml(labels[k])}</text>`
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
              `font-family="sans-serif" text-anchor="middle" fill="${fg}">${escapeXml(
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
        `<text x="${lx}" y="${ly + fs * 0.35}" font-size="${fs}" font-family="sans-serif" ` +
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
      const outerR = Math.min(w, h) / 2 + 38 - 24;
      const faceR = outerR - 20;
      if (faceR <= 0) return '';
      const minors = minor.length ? minor : autoTicks(c.min, c.max, 40);
      for (const t of minors) {
        if (!withinLimits(t, c.min, c.max)) continue;
        const ang = 225 - frac(t) * 270;
        const [ox, oy] = dialPoint(cx, cy, outerR, ang);
        const [ix, iy] = dialPoint(cx, cy, outerR - 7, ang);
        out.push(line(ox, oy, ix, iy, fg, 1));
      }
      major.forEach((t, k) => {
        if (!withinLimits(t, c.min, c.max)) return;
        const ang = 225 - frac(t) * 270;
        const [ox, oy] = dialPoint(cx, cy, outerR, ang);
        const [ix, iy] = dialPoint(cx, cy, outerR - 12, ang);
        out.push(line(ox, oy, ix, iy, fg, 2));
        if (k < labels.length) {
          const [lx, ly] = dialPoint(cx, cy, outerR + 9, ang);
          out.push(centered(lx, ly, labels[k]));
        }
      });
      out.push(
        `<circle cx="${cx}" cy="${cy}" r="${faceR}" fill="rgb(202,202,202)" stroke="rgb(90,90,90)"/>`
      );
      const innerR = faceR * 0.65;
      out.push(
        `<circle cx="${cx}" cy="${cy}" r="${innerR}" fill="rgb(238,238,238)" stroke="rgb(90,90,90)"/>`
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
                  `font-family="sans-serif" fill="${FRAME_COLOR}">${escapeXml(labels[k])}</text>`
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
                  `font-family="sans-serif" text-anchor="middle" fill="${FRAME_COLOR}">${escapeXml(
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
            `<text x="${lx}" y="${ly + fs * 0.35}" font-size="${fs}" font-family="sans-serif" ` +
              `text-anchor="middle" fill="${TICK_COLOR}">${escapeXml(labels[k])}</text>`
          );
        }
      });
      const va = startAngle + sweep * frac(c.value);
      const [nx, ny] = dialPoint(cxg, cyg, radius - 24, va);
      out.push(line(cxg, cyg, nx, ny, GAUGE_NEEDLE, 2));
      return out.join('');
    }
    case 'lamp':
      // Only the disc is painted: the corners keep the parent colour.
      return (
        `<circle cx="${cx}" cy="${cy}" r="${Math.max(0, Math.min(w, h) / 2 - 1)}" ` +
        `fill="${c.background || '#00ff00'}" stroke="#787878"/>`
      );
    case 'switch': {
      const on = c.value >= 1;
      const vertical = c.data?.vertical ?? false;
      const offLabel = c.items?.[0] ?? 'Off';
      const onLabel = c.items?.[1] ?? 'On';
      const thumb = (tx: number, ty: number): string =>
        `<circle cx="${tx}" cy="${ty}" r="9" fill="#ffffff" stroke="rgb(150,150,150)"/>`;
      const label = (lx: number, ly: number, anchor: string, txt: string): string =>
        `<text x="${lx}" y="${ly}" font-size="${fs}" font-family="sans-serif" ` +
        `text-anchor="${anchor}" fill="rgb(33,33,33)">${escapeXml(txt)}</text>`;
      if (vertical) {
        const tx = x + w / 2;
        return (
          `<rect x="${tx - 7}" y="${y}" width="14" height="${h}" rx="7" fill="${SWITCH_TRACK}"/>` +
          thumb(tx, on ? y + 7 : y + h - 7) +
          label(tx, y - 4, 'middle', onLabel) +
          label(tx, y + h + 4 + fs * 0.7, 'middle', offLabel)
        );
      }
      const cyt = y + h / 2;
      return (
        `<rect x="${x}" y="${cyt - 7}" width="${w}" height="14" rx="7" fill="${SWITCH_TRACK}"/>` +
        thumb(on ? x + w - 7 : x + 7, cyt) +
        label(x - 4, cyt + fs * 0.35, 'end', offLabel) +
        label(x + w + 4, cyt + fs * 0.35, 'start', onLabel)
      );
    }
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
          ? `<text x="${x + 8}" y="${y}" font-size="${fs}" font-family="sans-serif" ` +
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
