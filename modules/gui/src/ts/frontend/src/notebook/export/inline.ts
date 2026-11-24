//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Styled text of a block (bold, italic, code, colors, links) for every export format.
import { COLORS_DEFAULT } from '@blocknote/core';
//=============================================================================
export interface TextStyles {
  bold?: boolean;
  italic?: boolean;
  underline?: boolean;
  strike?: boolean;
  code?: boolean;
  textColor?: string;
  backgroundColor?: string;
}
export interface TextRun {
  text: string;
  styles: TextStyles;
  href?: string;
}
//=============================================================================
/** Flatten BlockNote inline content (a string, text items and links) into styled runs. */
export function inlineRuns(content: unknown): TextRun[] {
  if (typeof content === 'string') return content ? [{ text: content, styles: {} }] : [];
  if (!Array.isArray(content)) return [];
  const runs: TextRun[] = [];
  for (const item of content) {
    if (typeof item === 'string') runs.push({ text: item, styles: {} });
    else if (item?.type === 'link')
      for (const r of inlineRuns(item.content)) runs.push({ ...r, href: String(item.href ?? '') });
    else if (typeof item?.text === 'string')
      runs.push({ text: item.text, styles: item.styles ?? {} });
  }
  return runs;
}
//=============================================================================
export function plainText(runs: TextRun[]): string {
  return runs.map((r) => r.text).join('');
}
//=============================================================================
/** CSS color of a named BlockNote color, or "" for the default one. */
export function namedColor(name: unknown, part: 'text' | 'background'): string {
  const key = String(name ?? '');
  if (!key || key === 'default') return '';
  const entry = (COLORS_DEFAULT as Record<string, { text: string; background: string }>)[key];
  return entry ? entry[part] : '';
}
//=============================================================================
export function escHtml(s: string): string {
  return String(s).replace(
    /[<>&"]/g,
    (c) => ({ '<': '&lt;', '>': '&gt;', '&': '&amp;', '"': '&quot;' }[c] ?? c)
  );
}
//=============================================================================
export function runsToHtml(runs: TextRun[]): string {
  return runs
    .map((r) => {
      let html = escHtml(r.text).replace(/\n/g, '<br>');
      const s = r.styles;
      if (s.code) html = `<code>${html}</code>`;
      if (s.bold) html = `<strong>${html}</strong>`;
      if (s.italic) html = `<em>${html}</em>`;
      if (s.underline) html = `<u>${html}</u>`;
      if (s.strike) html = `<s>${html}</s>`;
      const color = namedColor(s.textColor, 'text');
      const bg = namedColor(s.backgroundColor, 'background');
      if (color || bg)
        html = `<span style="${color ? `color:${color};` : ''}${
          bg ? `background:${bg};` : ''
        }">${html}</span>`;
      if (r.href) html = `<a href="${escHtml(r.href)}">${html}</a>`;
      return html;
    })
    .join('');
}
//=============================================================================
function escMarkdown(s: string): string {
  return s.replace(/([\\`*_[\]])/g, '\\$1');
}
//=============================================================================
export function runsToMarkdown(runs: TextRun[]): string {
  return runs
    .map((r) => {
      const s = r.styles;
      const fence = r.text.includes('`') ? '`` ' : '`';
      let md = s.code ? fence + r.text + [...fence].reverse().join('') : escMarkdown(r.text);
      if (s.bold) md = `**${md}**`;
      if (s.italic) md = `*${md}*`;
      if (s.strike) md = `~~${md}~~`;
      if (s.underline) md = `<u>${md}</u>`;
      if (r.href) md = `[${md}](${r.href})`;
      return md.replace(/\n/g, '  \n');
    })
    .join('');
}
//=============================================================================
// Control characters other than tab and newline are not allowed in XML.
export function escXml(s: string): string {
  return String(s)
    .replace(/[\u0000-\u0008\u000b\u000c\u000e-\u001f]/g, '')
    .replace(/[<>&"]/g, (c) => ({ '<': '&lt;', '>': '&gt;', '&': '&amp;', '"': '&quot;' }[c] ?? c));
}
//=============================================================================
export interface DocxRunOptions {
  bold?: boolean;
  size?: number;
  mono?: boolean;
  color?: string;
}
/** One Word run; line breaks become w:br. */
export function docxRun(text: string, styles: TextStyles = {}, opts: DocxRunOptions = {}): string {
  const color = opts.color || namedColor(styles.textColor, 'text');
  const bg = namedColor(styles.backgroundColor, 'background');
  const mono = opts.mono || styles.code;
  const rpr =
    (mono ? '<w:rFonts w:ascii="Consolas" w:hAnsi="Consolas" w:cs="Consolas"/>' : '') +
    (opts.bold || styles.bold ? '<w:b/>' : '') +
    (styles.italic ? '<w:i/>' : '') +
    (styles.strike ? '<w:strike/>' : '') +
    (color ? `<w:color w:val="${color.replace('#', '').toUpperCase()}"/>` : '') +
    (opts.size ? `<w:sz w:val="${opts.size}"/>` : '') +
    (styles.underline ? '<w:u w:val="single"/>' : '') +
    (bg
      ? `<w:shd w:val="clear" w:color="auto" w:fill="${bg.replace('#', '').toUpperCase()}"/>`
      : '');
  const parts = String(text)
    .split('\n')
    .map((t) => `<w:t xml:space="preserve">${escXml(t)}</w:t>`)
    .join('<w:br/>');
  return `<w:r>${rpr ? `<w:rPr>${rpr}</w:rPr>` : ''}${parts}</w:r>`;
}
//=============================================================================
/** Word runs of styled text; `link` registers a hyperlink target and returns its id. */
export function runsToDocx(
  runs: TextRun[],
  link: (href: string) => string,
  opts: DocxRunOptions = {}
): string {
  return runs
    .map((r) => {
      if (!r.href) return docxRun(r.text, r.styles, opts);
      const run = docxRun(r.text, { ...r.styles, underline: true }, { ...opts, color: '#0563C1' });
      return `<w:hyperlink r:id="${link(r.href)}">${run}</w:hyperlink>`;
    })
    .join('');
}
//=============================================================================
