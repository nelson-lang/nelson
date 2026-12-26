//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
/* eslint-disable @typescript-eslint/no-explicit-any -- Notebook export accepts heterogeneous serialized block payloads. */
// Export helpers: plain-text `.m`, HTML, Markdown, Word (.docx) and Jupyter.
import { zipSync, strToU8 } from 'fflate';
import {
  escHtml,
  escXml,
  docxRun,
  inlineRuns,
  plainText,
  runsToDocx,
  runsToHtml,
  runsToMarkdown,
  type TextRun,
} from './export/inline';
import { controlToHtml, controlToText, controlView, type ControlView } from './export/controls';
import { latexToMathml, latexToOmml } from './export/math';
import { EXPORT_CSS } from './export/exportStyle';
//=============================================================================
export interface ExportOptions {
  /** Document title, used by the HTML page and the Word properties. */
  title?: string;
  /** False for a report without code: cells show only their results. */
  includeCode?: boolean;
  /** Translates the few UI words of the export (error prefix, empty control values). */
  translate?: (key: string) => string;
}
//=============================================================================
export function inlineText(block: any): string {
  return plainText(inlineRuns(block?.content));
}
//=============================================================================
function figuresOf(b: any): string[] {
  try {
    const figures = JSON.parse(b.props?.figures || '[]');
    return Array.isArray(figures) ? figures : [];
  } catch {
    return [];
  }
}
//=============================================================================
function isCell(b: any): boolean {
  return b?.type === 'codecell' || b?.type === 'livetask';
}
//=============================================================================
function cellCode(b: any): string {
  return b.type === 'codecell' ? String(b.props?.code ?? '') : liveTaskCode(b);
}
//=============================================================================
function translator(o: ExportOptions): (key: string) => string {
  return o.translate ?? ((key) => key);
}
//=============================================================================
function errorText(b: any, o: ExportOptions): string {
  const msg = String(b.props?.errorMsg ?? '').trim();
  return msg ? translator(o)('Error: %1').replace('%1', msg) : '';
}
//=============================================================================
// A control as it appears in a report; run buttons have no state worth printing.
function reportControl(b: any, o: ExportOptions): ControlView | null {
  const view = controlView(b, translator(o));
  return view && view.kind !== 'button' ? view : null;
}
//=============================================================================
function tableRows(b: any): TextRun[][][] {
  const rows = b?.content?.rows;
  if (!Array.isArray(rows)) return [];
  return rows.map((row: any) =>
    (row?.cells ?? []).map((cell: any) =>
      inlineRuns(cell?.type === 'tableCell' ? cell.content : cell)
    )
  );
}
//=============================================================================
function headerRowCount(b: any): number {
  return Math.max(0, Number(b?.content?.headerRows ?? 0) || 0);
}
//=============================================================================
const LIST_TYPES = new Set([
  'bulletListItem',
  'numberedListItem',
  'checkListItem',
  'toggleListItem',
]);
type Group = { list: string; items: any[] } | { block: any };
// Consecutive list items of one kind form a single list.
function groupBlocks(blocks: any[]): Group[] {
  const groups: Group[] = [];
  for (const b of blocks ?? []) {
    const kind = b?.type === 'toggleListItem' ? 'bulletListItem' : b?.type;
    const last = groups[groups.length - 1];
    if (!LIST_TYPES.has(b?.type)) groups.push({ block: b });
    else if (last && 'list' in last && last.list === kind) last.items.push(b);
    else groups.push({ list: kind, items: [b] });
  }
  return groups;
}
//=============================================================================
function childrenOf(b: any): any[] {
  return Array.isArray(b?.children) ? b.children : [];
}
//=============================================================================
// HTML (also the source of the PDF export, printed by the browser).
function htmlOf(blocks: any[], o: ExportOptions): string {
  return groupBlocks(blocks)
    .map((g) => ('list' in g ? htmlList(g.list, g.items, o) : htmlBlock(g.block, o)))
    .filter(Boolean)
    .join('\n');
}
//=============================================================================
function htmlList(kind: string, items: any[], o: ExportOptions): string {
  const start = Number(items[0]?.props?.start ?? 1);
  const open =
    kind === 'numberedListItem'
      ? `<ol${start > 1 ? ` start="${start}"` : ''}>`
      : kind === 'checkListItem'
        ? '<ul class="x-checklist">'
        : '<ul>';
  const close = kind === 'numberedListItem' ? '</ol>' : '</ul>';
  const lis = items.map((b) => {
    const done = kind === 'checkListItem' && b.props?.checked ? ' class="is-done"' : '';
    const nested = childrenOf(b).length ? htmlOf(childrenOf(b), o) : '';
    return `<li${done}>${runsToHtml(inlineRuns(b.content))}${nested}</li>`;
  });
  return open + lis.join('') + close;
}
//=============================================================================
function htmlBlock(b: any, o: ExportOptions): string {
  const html = htmlBlockBody(b, o);
  const nested = childrenOf(b).length ? htmlOf(childrenOf(b), o) : '';
  return nested ? `${html}<div style="margin-left:24px">${nested}</div>` : html;
}
//=============================================================================
function htmlBlockBody(b: any, o: ExportOptions): string {
  const p = b?.props ?? {};
  switch (b?.type) {
    case 'heading': {
      const level = Math.min(6, Math.max(1, Number(p.level) || 1));
      return `<h${level}>${runsToHtml(inlineRuns(b.content))}</h${level}>`;
    }
    case 'paragraph': {
      const runs = inlineRuns(b.content);
      return plainText(runs).trim() ? `<p>${runsToHtml(runs)}</p>` : '';
    }
    case 'quote':
      return `<blockquote>${runsToHtml(inlineRuns(b.content))}</blockquote>`;
    case 'codeBlock':
      return `<pre class="x-code-block">${escHtml(inlineText(b))}</pre>`;
    case 'divider':
      return '<hr>';
    case 'table': {
      const header = headerRowCount(b);
      const rows = tableRows(b).map((cells, r) => {
        const tag = r < header ? 'th' : 'td';
        return `<tr>${cells.map((c) => `<${tag}>${runsToHtml(c)}</${tag}>`).join('')}</tr>`;
      });
      return `<table class="x-table">${rows.join('')}</table>`;
    }
    case 'image': {
      if (!p.url) return '';
      const width = Number(p.previewWidth) > 0 ? ` style="width:${Number(p.previewWidth)}px"` : '';
      const caption = p.caption ? `<div class="x-caption">${escHtml(p.caption)}</div>` : '';
      return `<div class="x-image-wrap"><img class="x-image" src="${escHtml(p.url)}" alt="${escHtml(
        p.caption || p.name || ''
      )}"${width}/>${caption}</div>`;
    }
    case 'equation': {
      const math = latexToMathml(String(p.latex ?? ''));
      return `<div class="x-equation">${math || `<code>${escHtml(p.latex ?? '')}</code>`}</div>`;
    }
    case 'codecell':
    case 'livetask': {
      const parts: string[] = [];
      if (o.includeCode !== false) parts.push(`<pre class="x-code">${escHtml(cellCode(b))}</pre>`);
      const result: string[] = [];
      if (p.output) result.push(`<pre>${escHtml(String(p.output).replace(/\s+$/, ''))}</pre>`);
      if (errorText(b, o)) result.push(`<pre class="nls-error">${escHtml(errorText(b, o))}</pre>`);
      for (const src of figuresOf(b))
        result.push(`<div class="x-figure"><img src="${escHtml(src)}" alt="figure"/></div>`);
      if (result.length) parts.push(`<div class="x-result">${result.join('')}</div>`);
      return parts.length ? `<div class="x-cell">${parts.join('')}</div>` : '';
    }
    default: {
      const view = reportControl(b, o);
      if (view) return controlToHtml(view);
      if (controlView(b)) return '';
      const runs = inlineRuns(b?.content);
      return plainText(runs).trim() ? `<p>${runsToHtml(runs)}</p>` : '';
    }
  }
}
//=============================================================================
/** Standalone HTML document, also printed to PDF. */
export function blocksToHtml(blocks: any[], options: ExportOptions = {}): string {
  const title = options.title || 'Notebook';
  return (
    `<!doctype html><html><head><meta charset="utf-8"><title>${escHtml(title)}</title>` +
    `<style>${EXPORT_CSS}</style></head><body>\n${htmlOf(blocks, options)}\n</body></html>`
  );
}
//=============================================================================
// Markdown (GitHub flavor: tables, task lists, fenced code, $$ equations).
function mdOf(blocks: any[], o: ExportOptions, indent = ''): string[] {
  const chunks: string[] = [];
  for (const g of groupBlocks(blocks)) {
    if ('list' in g) {
      const start = Number(g.items[0]?.props?.start ?? 1);
      const lines = g.items.map((b, i) => {
        const prefix =
          g.list === 'numberedListItem'
            ? `${start + i}. `
            : g.list === 'checkListItem'
              ? `- [${b.props?.checked ? 'x' : ' '}] `
              : '- ';
        const head = indent + prefix + runsToMarkdown(inlineRuns(b.content));
        const sub = mdOf(childrenOf(b), o, indent + ' '.repeat(prefix.length));
        return [head, ...sub].join('\n');
      });
      chunks.push(lines.join('\n'));
      continue;
    }
    const md = mdBlock(g.block, o);
    if (md) chunks.push(indent ? md.replace(/^/gm, indent) : md);
    chunks.push(...mdOf(childrenOf(g.block), o, indent));
  }
  return chunks;
}
//=============================================================================
function fence(text: string, info = ''): string {
  const ticks = /```/.test(text) ? '````' : '```';
  return `${ticks}${info}\n${text}\n${ticks}`;
}
//=============================================================================
function mdTableCell(runs: TextRun[]): string {
  return (
    runsToMarkdown(runs)
      .replace(/\\/g, '\\\\')
      .replace(/\|/g, '\\|')
      .replace(/ {2}\n/g, '<br>') || ' '
  );
}
//=============================================================================
function mdBlock(b: any, o: ExportOptions): string {
  const p = b?.props ?? {};
  switch (b?.type) {
    case 'heading':
      return (
        '#'.repeat(Math.min(6, Math.max(1, Number(p.level) || 1))) +
        ' ' +
        runsToMarkdown(inlineRuns(b.content))
      );
    case 'paragraph':
      return runsToMarkdown(inlineRuns(b.content)).trim();
    case 'quote':
      return runsToMarkdown(inlineRuns(b.content)).replace(/^/gm, '> ');
    case 'codeBlock':
      return fence(inlineText(b), String(p.language ?? '').replace(/[^\w+-]/g, ''));
    case 'divider':
      return '---';
    case 'table': {
      const rows = tableRows(b);
      if (!rows.length) return '';
      const width = Math.max(...rows.map((r) => r.length));
      const line = (cells: TextRun[][]) =>
        '| ' +
        Array.from({ length: width }, (_, i) => mdTableCell(cells[i] ?? [])).join(' | ') +
        ' |';
      return [line(rows[0]), '|' + ' --- |'.repeat(width), ...rows.slice(1).map(line)].join('\n');
    }
    case 'image':
      return p.url
        ? `![${String(p.caption || p.name || 'image').replace(/[[\]]/g, '')}](${p.url})`
        : '';
    case 'equation':
      return `$$\n${p.latex ?? ''}\n$$`;
    case 'codecell':
    case 'livetask': {
      const parts: string[] = [];
      if (o.includeCode !== false) parts.push(fence(cellCode(b), 'nelson'));
      if (p.output) parts.push(fence(String(p.output).replace(/\s+$/, ''), 'text'));
      if (errorText(b, o)) parts.push(fence(errorText(b, o), 'text'));
      for (const src of figuresOf(b)) parts.push(`![figure](${src})`);
      return parts.join('\n\n');
    }
    default: {
      const view = reportControl(b, o);
      if (view) return controlToMarkdown(view);
      if (controlView(b)) return '';
      return runsToMarkdown(inlineRuns(b?.content)).trim();
    }
  }
}
//=============================================================================
function controlToMarkdown(v: ControlView): string {
  if (v.kind === 'check') return `- [${v.on ? 'x' : ' '}] **${v.label}** \`${v.varName}\``;
  return controlToText(v)
    .map((part) =>
      part.role === 'label'
        ? `**${part.text}**`
        : part.role === 'badge'
          ? `\`${part.text}\``
          : part.text
    )
    .join('');
}
//=============================================================================
export function blocksToMarkdown(blocks: any[], options: ExportOptions = {}): string {
  return mdOf(blocks, options).filter(Boolean).join('\n\n') + '\n';
}
//=============================================================================
function liveTaskCode(b: any): string {
  const op = b.props?.op ?? 'plot';
  const v = b.props?.inputVar || 'x';
  const out = b.props?.outVar || 'result';
  return op === 'plot' || op === 'bar' || op === 'hist' ? `${op}(${v})` : `${out} = ${op}(${v})`;
}
//=============================================================================
function splitKeep(text: string): string[] {
  const lines = String(text ?? '').split('\n');
  return lines.map((l, i) => (i < lines.length - 1 ? l + '\n' : l));
}
//=============================================================================
// data:<mime>[;base64],<payload> -> an nbformat output.data entry.
function figureToOutput(dataUrl: string): any | null {
  const m = /^data:([^;,]+)(;base64)?,(.*)$/s.exec(dataUrl);
  if (!m) return null;
  const mime = m[1];
  const isB64 = Boolean(m[2]);
  const payload = isB64 ? m[3] : decodeURIComponent(m[3]);
  return {
    output_type: 'display_data',
    metadata: {},
    data: { [mime]: mime.startsWith('image/svg') ? splitKeep(payload) : payload },
  };
}
//=============================================================================
// Markdown of the text blocks of one Jupyter cell; also used on import to tell
// whether the cell was edited outside Nelson.
function markdownCellSource(blocks: any[]): string {
  return mdOf(blocks, { includeCode: true }).filter(Boolean).join('\n\n');
}
//=============================================================================
/**
 * Convert the document to a Jupyter notebook (nbformat 4.5). Text blocks and
 * controls keep their original form in `metadata.nelson`, so they come back on import.
 */
export function blocksToIpynb(blocks: any[]): string {
  const cells: any[] = [];
  let cellId = 0;
  const nextId = () => `cell-${cellId++}`;
  let text: any[] = [];
  const flushText = () => {
    if (!text.length) return;
    cells.push({
      id: nextId(),
      cell_type: 'markdown',
      metadata: { nelson: { blocks: text } },
      source: splitKeep(markdownCellSource(text)),
    });
    text = [];
  };

  for (const b of blocks) {
    if (!isCell(b)) {
      text.push({
        type: b.type,
        props: stripOutputs(b.props ?? {}),
        content: b.content,
        children: b.children,
      });
      continue;
    }
    flushText();
    const outputs: any[] = [];
    if (b.props?.output)
      outputs.push({ output_type: 'stream', name: 'stdout', text: splitKeep(b.props.output) });
    const error = String(b.props?.errorMsg ?? '').trim();
    if (error)
      outputs.push({ output_type: 'error', ename: 'Error', evalue: error, traceback: [error] });
    for (const src of figuresOf(b)) {
      const out = figureToOutput(src);
      if (out) outputs.push(out);
    }
    cells.push({
      id: nextId(),
      cell_type: 'code',
      metadata:
        b.type === 'livetask'
          ? { nelson: { block: { type: b.type, props: stripOutputs(b.props ?? {}) } } }
          : {},
      execution_count: null,
      outputs,
      source: splitKeep(cellCode(b)),
    });
  }
  flushText();

  return JSON.stringify(
    {
      cells,
      metadata: {
        kernelspec: { name: 'nelson', display_name: 'Nelson', language: 'nelson' },
        language_info: { name: 'nelson', file_extension: '.m' },
      },
      nbformat: 4,
      nbformat_minor: 5,
    },
    null,
    1
  );
}
//=============================================================================
// Plain-text .m Live Code format. The file is a valid Nelson script (code runs,
// everything else is a comment) and round-trips back into the document. Each
// block starts with a `%% [kind]` marker.
function stripOutputs(props: Record<string, unknown>): Record<string, unknown> {
  const p = { ...props };
  delete p.output;
  delete p.figures;
  delete p.errorMsg;
  delete p.figureRefs;
  return p;
}
//=============================================================================
export function blocksToM(blocks: any[]): string {
  const lines: string[] = [];
  for (const b of blocks) {
    switch (b.type) {
      case 'heading':
        lines.push(`%% [heading:${b.props?.level ?? 1}] ${inlineText(b)}`);
        break;
      case 'paragraph':
      case 'bulletListItem':
      case 'numberedListItem':
        lines.push('%% [text]');
        for (const ln of inlineText(b).split('\n')) lines.push(`% ${ln}`);
        break;
      case 'equation':
        lines.push(`%% [equation] ${b.props?.latex ?? ''}`);
        break;
      case 'codecell':
        lines.push('%% [code]');
        for (const ln of String(b.props.code ?? '').split('\n')) lines.push(ln);
        break;
      default:
        // controls, live tasks, etc.: encode losslessly as a block marker.
        lines.push(
          `%% [block] ${JSON.stringify({ type: b.type, props: stripOutputs(b.props ?? {}) })}`
        );
    }
    lines.push('');
  }
  return lines.join('\n');
}
//=============================================================================
export function mToBlocks(text: string): any[] {
  const src = text.replace(/\r\n/g, '\n').split('\n');
  const blocks: any[] = [];
  let i = 0;
  const marker = /^%%\s*\[(\w+)(?::(\d+))?\]\s?(.*)$/;
  while (i < src.length) {
    const m = marker.exec(src[i]);
    if (!m) {
      i++;
      continue;
    }
    const kind = m[1];
    const arg = m[3];
    i++;
    if (kind === 'heading') {
      blocks.push({ type: 'heading', props: { level: Number(m[2] || 1) }, content: arg });
    } else if (kind === 'equation') {
      blocks.push({ type: 'equation', props: { latex: arg } });
    } else if (kind === 'block') {
      try {
        blocks.push(JSON.parse(arg));
      } catch {
        /* skip malformed */
      }
    } else if (kind === 'text') {
      const parts: string[] = [];
      while (i < src.length && !marker.test(src[i])) {
        const ln = src[i];
        if (ln.startsWith('% ')) parts.push(ln.slice(2));
        else if (ln === '%') parts.push('');
        else if (ln.trim() !== '') parts.push(ln);
        i++;
      }
      blocks.push({ type: 'paragraph', content: parts.join('\n').replace(/\n+$/, '') });
    } else if (kind === 'code') {
      const parts: string[] = [];
      while (i < src.length && !marker.test(src[i])) {
        parts.push(src[i]);
        i++;
      }
      blocks.push({ type: 'codecell', props: { code: parts.join('\n').replace(/\n+$/, '') } });
    }
  }
  return blocks;
}
//=============================================================================
/** True when a `.m` is a Notebook saved by Nelson (has `%% [kind]` markers). */
export function isMarkedLiveM(text: string): boolean {
  return /^\s*%%\s*\[\w+/m.test(text);
}
/**
 * Convert a plain Nelson `.m` script into Notebook blocks ("open as Live
 * Script"): `%% Title` becomes a section heading, `%` comment lines become
 * formatted text, and runs of code become code cells.
 */
export function mScriptToBlocks(text: string): any[] {
  const src = text.replace(/\r\n/g, '\n').split('\n');
  const blocks: any[] = [];
  let code: string[] = [];
  let txt: string[] = [];
  const flushCode = () => {
    const c = code.join('\n').replace(/^\n+|\n+$/g, '');
    if (c.trim()) blocks.push({ type: 'codecell', props: { code: c } });
    code = [];
  };
  const flushText = () => {
    const t = txt.join('\n').replace(/^\n+|\n+$/g, '');
    if (t.trim()) blocks.push({ type: 'paragraph', content: t });
    txt = [];
  };
  for (const line of src) {
    if (/^\s*%%/.test(line)) {
      flushText();
      flushCode();
      const title = line.replace(/^\s*%%\s?/, '').trim();
      if (title) blocks.push({ type: 'heading', props: { level: 2 }, content: title });
    } else if (/^\s*%/.test(line)) {
      flushCode();
      txt.push(line.replace(/^\s*%\s?/, ''));
    } else if (line.trim() === '') {
      if (code.length) code.push('');
      else flushText();
    } else {
      flushText();
      code.push(line);
    }
  }
  flushText();
  flushCode();
  return blocks;
}
//=============================================================================
// Native Word (.docx): a valid OOXML package built with fflate, with real
// heading and list styles, tables, hyperlinks, Office Math equations and images.
function b64ToBytes(b64: string): Uint8Array {
  const bin = atob(b64);
  const out = new Uint8Array(bin.length);
  for (let i = 0; i < bin.length; i++) out[i] = bin.charCodeAt(i);
  return out;
}
//=============================================================================
// PNG IHDR holds width/height as big-endian uint32 at bytes 16 and 20.
function pngSize(bytes: Uint8Array): { w: number; h: number } {
  if (bytes.length < 24) return { w: 480, h: 320 };
  const u32 = (o: number) =>
    (bytes[o] << 24) | (bytes[o + 1] << 16) | (bytes[o + 2] << 8) | bytes[o + 3];
  return { w: u32(16) >>> 0, h: u32(20) >>> 0 };
}
//=============================================================================
// JPEG size from the first start-of-frame marker.
function jpegSize(bytes: Uint8Array): { w: number; h: number } {
  let i = 2;
  while (i + 9 < bytes.length) {
    if (bytes[i] !== 0xff) break;
    const marker = bytes[i + 1];
    const length = (bytes[i + 2] << 8) | bytes[i + 3];
    if (marker >= 0xc0 && marker <= 0xc3)
      return { h: (bytes[i + 5] << 8) | bytes[i + 6], w: (bytes[i + 7] << 8) | bytes[i + 8] };
    i += 2 + length;
  }
  return { w: 480, h: 320 };
}
//=============================================================================
const EMU_PER_PX = 9525;
const MAX_WIDTH_EMU = 5486400; // ~6 inches
function docxDrawing(rId: string, picId: number, wEmu: number, hEmu: number): string {
  return (
    '<w:r><w:drawing>' +
    '<wp:inline distT="0" distB="0" distL="0" distR="0">' +
    `<wp:extent cx="${wEmu}" cy="${hEmu}"/><wp:docPr id="${picId}" name="Figure ${picId}"/>` +
    '<a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture">' +
    '<pic:pic>' +
    `<pic:nvPicPr><pic:cNvPr id="${picId}" name="fig${picId}"/><pic:cNvPicPr/></pic:nvPicPr>` +
    `<pic:blipFill><a:blip r:embed="${rId}"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill>` +
    `<pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="${wEmu}" cy="${hEmu}"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr>` +
    '</pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r>'
  );
}
//=============================================================================
const W_NS =
  'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" ' +
  'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ' +
  'xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math" ' +
  'xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" ' +
  'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' +
  'xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"';
const XML_HEAD = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>';
const REL = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships';
const BORDER = (side: string, color = 'D4D4D4', size = 4) =>
  `<w:${side} w:val="single" w:sz="${size}" w:space="4" w:color="${color}"/>`;
//=============================================================================
function docxStyles(): string {
  const heading = (n: number, size: number) =>
    `<w:style w:type="paragraph" w:styleId="Heading${n}"><w:name w:val="heading ${n}"/><w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/>` +
    `<w:pPr><w:keepNext/><w:spacing w:before="${
      n < 3 ? 320 : 220
    }" w:after="100"/><w:outlineLvl w:val="${n - 1}"/></w:pPr>` +
    `<w:rPr><w:b/><w:color w:val="1F1F1F"/><w:sz w:val="${size}"/></w:rPr></w:style>`;
  const mono =
    '<w:rFonts w:ascii="Consolas" w:hAnsi="Consolas" w:cs="Consolas"/><w:sz w:val="19"/>';
  const box = `<w:pBdr>${['top', 'left', 'bottom', 'right']
    .map((s) => BORDER(s))
    .join('')}</w:pBdr>`;
  return (
    XML_HEAD +
    `<w:styles ${W_NS}>` +
    '<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri" w:cs="Calibri" w:eastAsia="Calibri"/><w:color w:val="1F1F1F"/><w:sz w:val="22"/></w:rPr></w:rPrDefault>' +
    '<w:pPrDefault><w:pPr><w:spacing w:after="120" w:line="276" w:lineRule="auto"/></w:pPr></w:pPrDefault></w:docDefaults>' +
    '<w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/><w:qFormat/></w:style>' +
    heading(1, 40) +
    heading(2, 32) +
    heading(3, 27) +
    heading(4, 24) +
    heading(5, 22) +
    heading(6, 22) +
    `<w:style w:type="paragraph" w:styleId="NelsonCode"><w:name w:val="Nelson Code"/><w:basedOn w:val="Normal"/><w:pPr>${box}<w:shd w:val="clear" w:color="auto" w:fill="F3F3F3"/><w:spacing w:before="120" w:after="60" w:line="240" w:lineRule="auto"/><w:ind w:left="96" w:right="96"/></w:pPr><w:rPr>${mono}</w:rPr></w:style>` +
    `<w:style w:type="paragraph" w:styleId="NelsonOutput"><w:name w:val="Nelson Output"/><w:basedOn w:val="Normal"/><w:pPr><w:pBdr>${BORDER(
      'left',
      'D4D4D4',
      18
    )}</w:pBdr><w:spacing w:after="60" w:line="240" w:lineRule="auto"/><w:ind w:left="200"/></w:pPr><w:rPr>${mono}</w:rPr></w:style>` +
    '<w:style w:type="paragraph" w:styleId="NelsonError"><w:name w:val="Nelson Error"/><w:basedOn w:val="NelsonOutput"/><w:rPr><w:color w:val="C4314B"/></w:rPr></w:style>' +
    `<w:style w:type="paragraph" w:styleId="NelsonControl"><w:name w:val="Nelson Control"/><w:basedOn w:val="Normal"/><w:pPr><w:pBdr>${BORDER(
      'top'
    )}${BORDER('left', '0072BD', 18)}${BORDER('bottom')}${BORDER(
      'right'
    )}</w:pBdr><w:shd w:val="clear" w:color="auto" w:fill="F3F3F3"/><w:spacing w:before="120" w:after="120"/><w:ind w:left="96" w:right="3600"/></w:pPr><w:rPr><w:sz w:val="20"/></w:rPr></w:style>` +
    `<w:style w:type="paragraph" w:styleId="Quote"><w:name w:val="Quote"/><w:basedOn w:val="Normal"/><w:qFormat/><w:pPr><w:pBdr>${BORDER(
      'left',
      'D4D4D4',
      18
    )}</w:pBdr><w:ind w:left="240"/></w:pPr><w:rPr><w:color w:val="6A6A6A"/></w:rPr></w:style>` +
    '<w:style w:type="paragraph" w:styleId="NelsonEquation"><w:name w:val="Nelson Equation"/><w:basedOn w:val="Normal"/><w:pPr><w:spacing w:before="120" w:after="120"/><w:jc w:val="center"/></w:pPr></w:style>' +
    '<w:style w:type="paragraph" w:styleId="Caption"><w:name w:val="caption"/><w:basedOn w:val="Normal"/><w:qFormat/><w:rPr><w:i/><w:color w:val="6A6A6A"/><w:sz w:val="18"/></w:rPr></w:style>' +
    '<w:style w:type="paragraph" w:styleId="ListParagraph"><w:name w:val="List Paragraph"/><w:basedOn w:val="Normal"/><w:pPr><w:spacing w:after="40"/><w:contextualSpacing/></w:pPr></w:style>' +
    '</w:styles>'
  );
}
//=============================================================================
const BULLETS = ['•', '◦', '▪'];
const NUMBER_FORMATS = ['decimal', 'lowerLetter', 'lowerRoman'];
function docxNumbering(numberedLists: number[]): string {
  const levels = (bullet: boolean) =>
    Array.from({ length: 9 }, (_, l) => {
      const fmt = bullet ? 'bullet' : NUMBER_FORMATS[l % 3];
      const text = bullet ? BULLETS[l % 3] : `%${l + 1}.`;
      return (
        `<w:lvl w:ilvl="${l}"><w:start w:val="1"/><w:numFmt w:val="${fmt}"/><w:lvlText w:val="${text}"/><w:lvlJc w:val="left"/>` +
        `<w:pPr><w:ind w:left="${360 * (l + 2)}" w:hanging="360"/></w:pPr></w:lvl>`
      );
    }).join('');
  // numId 1 is every bullet list; each numbered list gets its own numId so it restarts.
  const restart = (numId: number, start: number) =>
    `<w:num w:numId="${numId}"><w:abstractNumId w:val="1"/>` +
    Array.from(
      { length: 9 },
      (_, l) =>
        `<w:lvlOverride w:ilvl="${l}"><w:startOverride w:val="${l ? 1 : start}"/></w:lvlOverride>`
    ).join('') +
    '</w:num>';
  return (
    XML_HEAD +
    `<w:numbering ${W_NS}>` +
    `<w:abstractNum w:abstractNumId="0"><w:multiLevelType w:val="hybridMultilevel"/>${levels(
      true
    )}</w:abstractNum>` +
    `<w:abstractNum w:abstractNumId="1"><w:multiLevelType w:val="hybridMultilevel"/>${levels(
      false
    )}</w:abstractNum>` +
    '<w:num w:numId="1"><w:abstractNumId w:val="0"/></w:num>' +
    numberedLists.map((start, i) => restart(i + 2, start)).join('') +
    '</w:numbering>'
  );
}
//=============================================================================
function para(runs: string, pPr = ''): string {
  return `<w:p>${pPr ? `<w:pPr>${pPr}</w:pPr>` : ''}${runs}</w:p>`;
}
//=============================================================================
function styled(style: string, extra = ''): string {
  return `<w:pStyle w:val="${style}"/>${extra}`;
}
//=============================================================================
function controlRuns(v: ControlView): string {
  return controlToText(v)
    .map((part) => {
      switch (part.role) {
        case 'label':
          return docxRun(part.text, { bold: true });
        case 'badge':
          return docxRun(part.text, {}, { mono: true, color: '#0072BD', size: 18 });
        case 'value':
          return docxRun(part.text, { bold: true }, { mono: true });
        case 'swatch':
          return docxRun(part.text, {}, { color: v.color, size: 28 });
        case 'dim':
          return docxRun(part.text, {}, { mono: true, color: '#6A6A6A', size: 18 });
        default:
          return docxRun(part.text, {}, { mono: /[─━●]/.test(part.text) });
      }
    })
    .join('');
}
//=============================================================================
export function blocksToDocx(blocks: any[], options: ExportOptions = {}): Uint8Array {
  const o = options;
  const body: string[] = [];
  const media: Record<string, Uint8Array> = {};
  const docRels: string[] = [
    `<Relationship Id="rIdStyles" Type="${REL}/styles" Target="styles.xml"/>`,
    `<Relationship Id="rIdNumbering" Type="${REL}/numbering" Target="numbering.xml"/>`,
  ];
  const links = new Map<string, string>();
  const numberedLists: number[] = [];
  let mediaSeq = 0;

  const link = (href: string): string => {
    let id = links.get(href);
    if (!id) {
      id = `rIdLink${links.size + 1}`;
      links.set(href, id);
      docRels.push(
        `<Relationship Id="${id}" Type="${REL}/hyperlink" Target="${escXml(
          href
        )}" TargetMode="External"/>`
      );
    }
    return id;
  };

  // An embedded PNG or JPEG run, or "" for any other source.
  const image = (src: string, widthPx = 0): string => {
    const m = /^data:image\/(png|jpe?g);base64,(.*)$/s.exec(String(src));
    if (!m) return '';
    const bytes = b64ToBytes(m[2].replace(/\s+/g, ''));
    const ext = m[1] === 'png' ? 'png' : 'jpeg';
    const n = ++mediaSeq;
    const name = `media/fig${n}.${ext}`;
    media[`word/${name}`] = bytes;
    const rId = `rIdImg${n}`;
    docRels.push(`<Relationship Id="${rId}" Type="${REL}/image" Target="${name}"/>`);
    const { w, h } = ext === 'png' ? pngSize(bytes) : jpegSize(bytes);
    const scale = widthPx > 0 && w > 0 ? widthPx / w : 1;
    let wEmu = Math.round(w * scale * EMU_PER_PX);
    let hEmu = Math.round(h * scale * EMU_PER_PX);
    if (wEmu > MAX_WIDTH_EMU) {
      hEmu = Math.round((hEmu * MAX_WIDTH_EMU) / wEmu);
      wEmu = MAX_WIDTH_EMU;
    }
    return docxDrawing(rId, n, wEmu, hEmu);
  };

  const listItems = (kind: string, items: any[], level: number) => {
    let numId = 1;
    if (kind === 'numberedListItem') {
      numberedLists.push(Math.max(1, Number(items[0]?.props?.start ?? 1) || 1));
      numId = numberedLists.length + 1;
    }
    for (const b of items) {
      const runs = runsToDocx(inlineRuns(b.content), link);
      if (kind === 'checkListItem') {
        const box = docxRun(b.props?.checked ? '☑ ' : '☐ ', {}, { color: '#0072BD' });
        body.push(
          para(box + runs, styled('ListParagraph', `<w:ind w:left="${360 * (level + 1)}"/>`))
        );
      } else {
        const num = `<w:numPr><w:ilvl w:val="${Math.min(
          8,
          level
        )}"/><w:numId w:val="${numId}"/></w:numPr>`;
        body.push(para(runs, styled('ListParagraph', num)));
      }
      walk(childrenOf(b), level + 1);
    }
  };

  const table = (b: any) => {
    const rows = tableRows(b);
    if (!rows.length) return;
    const header = headerRowCount(b);
    const width = Math.max(...rows.map((r) => r.length));
    const col = Math.floor(9000 / Math.max(1, width));
    const borders = ['top', 'left', 'bottom', 'right', 'insideH', 'insideV']
      .map((s) => `<w:${s} w:val="single" w:sz="4" w:space="0" w:color="D4D4D4"/>`)
      .join('');
    const tr = rows.map((cells, r) => {
      const head = r < header;
      const tcs = Array.from({ length: width }, (_, i) => {
        const shd = head ? '<w:shd w:val="clear" w:color="auto" w:fill="F3F3F3"/>' : '';
        const runs = runsToDocx(cells[i] ?? [], link, head ? { bold: true } : {});
        return `<w:tc><w:tcPr><w:tcW w:w="${col}" w:type="dxa"/>${shd}</w:tcPr>${para(
          runs,
          '<w:spacing w:after="0"/>'
        )}</w:tc>`;
      });
      return `<w:tr>${head ? '<w:trPr><w:tblHeader/></w:trPr>' : ''}${tcs.join('')}</w:tr>`;
    });
    body.push(
      `<w:tbl><w:tblPr><w:tblW w:w="0" w:type="auto"/><w:tblBorders>${borders}</w:tblBorders>` +
        '<w:tblCellMar><w:left w:w="100" w:type="dxa"/><w:right w:w="100" w:type="dxa"/></w:tblCellMar></w:tblPr>' +
        `<w:tblGrid>${`<w:gridCol w:w="${col}"/>`.repeat(width)}</w:tblGrid>${tr.join('')}</w:tbl>`
    );
    body.push(para('', '<w:spacing w:after="0"/>'));
  };

  const block = (b: any, level: number) => {
    const p = b?.props ?? {};
    const indent = level ? `<w:ind w:left="${360 * level}"/>` : '';
    switch (b?.type) {
      case 'heading': {
        const lvl = Math.min(6, Math.max(1, Number(p.level) || 1));
        body.push(para(runsToDocx(inlineRuns(b.content), link), styled(`Heading${lvl}`)));
        break;
      }
      case 'paragraph': {
        const runs = inlineRuns(b.content);
        if (plainText(runs).trim()) body.push(para(runsToDocx(runs, link), indent));
        break;
      }
      case 'quote':
        body.push(para(runsToDocx(inlineRuns(b.content), link), styled('Quote')));
        break;
      case 'codeBlock':
        body.push(para(docxRun(inlineText(b)), styled('NelsonCode')));
        break;
      case 'divider':
        body.push(para('', `<w:pBdr>${BORDER('bottom')}</w:pBdr>`));
        break;
      case 'table':
        table(b);
        break;
      case 'image': {
        const drawing = image(p.url, Number(p.previewWidth) || 0);
        if (drawing) body.push(para(drawing, indent));
        else if (p.url)
          body.push(
            para(
              runsToDocx([{ text: String(p.name || p.url), styles: {}, href: String(p.url) }], link)
            )
          );
        if (p.caption) body.push(para(docxRun(String(p.caption)), styled('Caption')));
        break;
      }
      case 'equation': {
        const omml = latexToOmml(String(p.latex ?? ''));
        body.push(
          para(omml || docxRun(String(p.latex ?? ''), {}, { mono: true }), styled('NelsonEquation'))
        );
        break;
      }
      case 'codecell':
      case 'livetask': {
        if (options.includeCode !== false)
          body.push(para(docxRun(cellCode(b)), styled('NelsonCode')));
        if (p.output)
          body.push(para(docxRun(String(p.output).replace(/\s+$/, '')), styled('NelsonOutput')));
        if (errorText(b, o)) body.push(para(docxRun(errorText(b, o)), styled('NelsonError')));
        for (const src of figuresOf(b)) {
          const drawing = image(src);
          if (drawing) body.push(para(drawing));
        }
        break;
      }
      default: {
        const view = reportControl(b, o);
        if (view) body.push(para(controlRuns(view), styled('NelsonControl')));
        else if (!controlView(b)) {
          const runs = inlineRuns(b?.content);
          if (plainText(runs).trim()) body.push(para(runsToDocx(runs, link), indent));
        }
      }
    }
    walk(childrenOf(b), level + 1);
  };

  const walk = (list: any[], level: number) => {
    for (const g of groupBlocks(list)) {
      if ('list' in g) listItems(g.list, g.items, level);
      else block(g.block, level);
    }
  };
  walk(blocks, 0);

  const title = escXml(options.title || 'Notebook');
  const documentXml =
    XML_HEAD +
    `<w:document ${W_NS}><w:body>${body.join('')}` +
    '<w:sectPr><w:pgSz w:w="11906" w:h="16838"/><w:pgMar w:top="1134" w:right="1134" w:bottom="1134" w:left="1134" w:header="708" w:footer="708" w:gutter="0"/></w:sectPr>' +
    '</w:body></w:document>';
  const contentTypes =
    XML_HEAD +
    '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' +
    '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' +
    '<Default Extension="xml" ContentType="application/xml"/>' +
    '<Default Extension="png" ContentType="image/png"/>' +
    '<Default Extension="jpeg" ContentType="image/jpeg"/>' +
    '<Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>' +
    '<Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>' +
    '<Override PartName="/word/numbering.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.numbering+xml"/>' +
    '<Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/>' +
    '</Types>';
  const rootRels =
    XML_HEAD +
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' +
    `<Relationship Id="rId1" Type="${REL}/officeDocument" Target="word/document.xml"/>` +
    '<Relationship Id="rId2" Type="http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties" Target="docProps/core.xml"/>' +
    '</Relationships>';
  const coreXml =
    XML_HEAD +
    '<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties" xmlns:dc="http://purl.org/dc/elements/1.1/">' +
    `<dc:title>${title}</dc:title><dc:creator>Nelson</dc:creator></cp:coreProperties>`;
  const documentRels =
    XML_HEAD +
    `<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">${docRels.join(
      ''
    )}</Relationships>`;

  return zipSync({
    '[Content_Types].xml': strToU8(contentTypes),
    '_rels/.rels': strToU8(rootRels),
    'docProps/core.xml': strToU8(coreXml),
    'word/document.xml': strToU8(documentXml),
    'word/styles.xml': strToU8(docxStyles()),
    'word/numbering.xml': strToU8(docxNumbering(numberedLists)),
    'word/_rels/document.xml.rels': strToU8(documentRels),
    ...media,
  });
}
//=============================================================================
// Jupyter import: a nbformat notebook back into Notebook blocks.
function joinSrc(s: unknown): string {
  return Array.isArray(s) ? (s as string[]).join('') : String(s ?? '');
}
//=============================================================================
// Markdown written in Jupyter: headings, lists, task lists, quotes, fences and $$ equations.
function markdownToBlocks(src: string): any[] {
  const blocks: any[] = [];
  const lines = src.replace(/\r\n/g, '\n').split('\n');
  for (let i = 0; i < lines.length; i++) {
    const line = lines[i];
    const fenceOpen = /^(`{3,})\s*([\w+-]*)\s*$/.exec(line);
    if (fenceOpen) {
      const body: string[] = [];
      while (++i < lines.length && !lines[i].startsWith(fenceOpen[1])) body.push(lines[i]);
      blocks.push({
        type: 'codeBlock',
        props: { language: fenceOpen[2] || 'text' },
        content: body.join('\n'),
      });
      continue;
    }
    if (/^\s*\$\$/.test(line)) {
      let latex = line.replace(/^\s*\$\$/, '');
      if (/\$\$\s*$/.test(latex)) latex = latex.replace(/\$\$\s*$/, '');
      else {
        const body = [latex];
        while (++i < lines.length && !/\$\$\s*$/.test(lines[i])) body.push(lines[i]);
        if (i < lines.length) body.push(lines[i].replace(/\$\$\s*$/, ''));
        latex = body.join('\n');
      }
      blocks.push({ type: 'equation', props: { latex: latex.trim() } });
      continue;
    }
    let m: RegExpExecArray | null;
    if ((m = /^(#{1,6})\s+(.*)$/.exec(line)))
      blocks.push({ type: 'heading', props: { level: m[1].length }, content: m[2] });
    else if ((m = /^\s*[-*+]\s+\[([ xX])\]\s+(.*)$/.exec(line)))
      blocks.push({ type: 'checkListItem', props: { checked: m[1] !== ' ' }, content: m[2] });
    else if ((m = /^\s*[-*+]\s+(.*)$/.exec(line)))
      blocks.push({ type: 'bulletListItem', content: m[1] });
    else if ((m = /^\s*\d+[.)]\s+(.*)$/.exec(line)))
      blocks.push({ type: 'numberedListItem', content: m[1] });
    else if ((m = /^>\s?(.*)$/.exec(line))) blocks.push({ type: 'quote', content: m[1] });
    else if (line.trim()) blocks.push({ type: 'paragraph', content: line });
  }
  return blocks;
}
//=============================================================================
export function ipynbToBlocks(text: string): any[] | null {
  let nb: any;
  try {
    nb = JSON.parse(text);
  } catch {
    return null;
  }
  if (!nb || !Array.isArray(nb.cells)) return null;
  const blocks: any[] = [];
  for (const cell of nb.cells) {
    const src = joinSrc(cell.source);
    const saved = cell.metadata?.nelson;
    if (cell.cell_type === 'code') {
      let output = '';
      let errorMsg = '';
      const figs: string[] = [];
      for (const o of cell.outputs ?? []) {
        if (o.output_type === 'stream') output += joinSrc(o.text);
        else if (o.output_type === 'error')
          errorMsg += (errorMsg ? '\n' : '') + String(o.evalue ?? o.ename ?? '');
        else if (
          (o.output_type === 'display_data' || o.output_type === 'execute_result') &&
          o.data
        ) {
          if (o.data['image/png'])
            figs.push('data:image/png;base64,' + joinSrc(o.data['image/png']).replace(/\s+/g, ''));
          else if (o.data['image/svg+xml'])
            figs.push('data:image/svg+xml,' + encodeURIComponent(joinSrc(o.data['image/svg+xml'])));
          else if (o.data['text/plain']) output += joinSrc(o.data['text/plain']);
        }
      }
      const results = {
        output: output.replace(/\s+$/, ''),
        figures: JSON.stringify(figs),
        errorMsg,
      };
      if (saved?.block?.type === 'livetask' && liveTaskCode(saved.block) === src.replace(/\n$/, ''))
        blocks.push({ type: 'livetask', props: { ...saved.block.props, ...results } });
      else blocks.push({ type: 'codecell', props: { code: src.replace(/\n$/, ''), ...results } });
    } else if (Array.isArray(saved?.blocks) && markdownCellSource(saved.blocks) === src) {
      // Unchanged since Nelson wrote it: restore the original blocks, controls included.
      blocks.push(...JSON.parse(JSON.stringify(saved.blocks)));
    } else {
      blocks.push(...markdownToBlocks(src));
    }
  }
  return blocks;
}
//=============================================================================
