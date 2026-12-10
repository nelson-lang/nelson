//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The text of a label or a button with the 'html' interpreter. The page reads a subset of
// HTML: text formatting, lists, tables and inline styles. The markup is rebuilt from what it
// allows, never passed on: a script, an event attribute or a link target cannot get through.
//=============================================================================
const ALLOWED_TAGS = new Set([
  'a',
  'abbr',
  'b',
  'big',
  'blockquote',
  'br',
  'center',
  'cite',
  'code',
  'dd',
  'del',
  'div',
  'dl',
  'dt',
  'em',
  'font',
  'h1',
  'h2',
  'h3',
  'h4',
  'h5',
  'h6',
  'hr',
  'i',
  'ins',
  'kbd',
  'li',
  'mark',
  'ol',
  'p',
  'pre',
  'q',
  's',
  'samp',
  'small',
  'span',
  'strike',
  'strong',
  'sub',
  'sup',
  'table',
  'tbody',
  'td',
  'tfoot',
  'th',
  'thead',
  'tr',
  'tt',
  'u',
  'ul',
  'var',
  'wbr',
]);
const VOID_TAGS = new Set(['br', 'hr', 'wbr']);
// elements whose content is not text
const DROPPED_CONTENT =
  /<(script|style|iframe|object|embed|template|textarea|title)\b[\s\S]*?<\/\1\s*>/gi;
const STYLE_PROPERTIES = new Set([
  'background-color',
  'border',
  'color',
  'font-family',
  'font-size',
  'font-style',
  'font-weight',
  'line-height',
  'margin',
  'padding',
  'text-align',
  'text-decoration',
  'vertical-align',
]);
// sizes 1 to 7 of a font element, as a browser reads them
const FONT_SIZES = ['x-small', 'small', 'medium', 'large', 'x-large', 'xx-large', 'xxx-large'];
//=============================================================================
function escapeAttribute(value: string): string {
  return value.replace(/[&<>"']/g, (c) => `&#${c.charCodeAt(0)};`);
}
//=============================================================================
// text between tags: an entity stays, a lone & or an angle bracket is escaped
function escapeText(text: string): string {
  return text.replace(/&(?![a-zA-Z][a-zA-Z0-9]*;|#[0-9]+;|#x[0-9a-fA-F]+;)|[<>]/g, (c) =>
    c === '&' ? '&amp;' : c === '<' ? '&lt;' : '&gt;'
  );
}
//=============================================================================
// the declarations of a style attribute kept: known properties with plain values
function safeStyle(style: string): string {
  return style
    .split(';')
    .map((declaration) => {
      const colon = declaration.indexOf(':');
      if (colon < 0) return '';
      const name = declaration.slice(0, colon).trim().toLowerCase();
      const value = declaration.slice(colon + 1).trim();
      if (!STYLE_PROPERTIES.has(name) || !value) return '';
      if (/url\s*\(|expression|javascript:|[<>\\]/i.test(value)) return '';
      return `${name}: ${value}`;
    })
    .filter((d) => d)
    .join('; ');
}
//=============================================================================
function readAttributes(source: string): Map<string, string> {
  const attributes = new Map<string, string>();
  const re = /([a-zA-Z][a-zA-Z0-9-]*)\s*(?:=\s*(?:"([^"]*)"|'([^']*)'|([^\s"'>]+)))?/g;
  for (let m = re.exec(source); m; m = re.exec(source)) {
    attributes.set(m[1].toLowerCase(), m[2] ?? m[3] ?? m[4] ?? '');
  }
  return attributes;
}
//=============================================================================
// the opening tag as it is written back: only a style (and the attributes of a font, made a
// style) passes
function openingTag(tag: string, source: string): string {
  const attributes = readAttributes(source);
  const declarations: string[] = [];
  if (tag === 'font') {
    const color = attributes.get('color');
    if (color) declarations.push(`color: ${color}`);
    const face = attributes.get('face');
    if (face) declarations.push(`font-family: ${face}`);
    const size = Number(attributes.get('size'));
    if (Number.isInteger(size) && size >= 1 && size <= 7) {
      declarations.push(`font-size: ${FONT_SIZES[size - 1]}`);
    }
  }
  if (tag === 'a') declarations.push('color: #0000ee', 'text-decoration: underline');
  const style = safeStyle([...declarations, attributes.get('style') ?? ''].join(';'));
  // a link is shown as one but goes nowhere
  const name = tag === 'a' || tag === 'font' ? 'span' : tag;
  return style ? `<${name} style="${escapeAttribute(style)}">` : `<${name}>`;
}
//=============================================================================
// HTML the page can show for the text
export function controlHtml(text: string): string {
  const source = text.replace(/<!--[\s\S]*?-->/g, '').replace(DROPPED_CONTENT, '');
  const open: string[] = [];
  let out = '';
  let last = 0;
  const re = /<(\/?)([a-zA-Z][a-zA-Z0-9]*)([^>]*)>/g;
  for (let m = re.exec(source); m; m = re.exec(source)) {
    out += escapeText(source.slice(last, m.index));
    last = m.index + m[0].length;
    const tag = m[2].toLowerCase();
    if (!ALLOWED_TAGS.has(tag)) continue;
    const written = tag === 'a' || tag === 'font' ? 'span' : tag;
    if (m[1]) {
      const at = open.lastIndexOf(written);
      if (at < 0) continue;
      while (open.length > at) out += `</${open.pop()}>`;
    } else if (VOID_TAGS.has(tag)) {
      out += `<${tag}>`;
    } else {
      out += openingTag(tag, m[3]);
      open.push(written);
    }
  }
  out += escapeText(source.slice(last));
  while (open.length) out += `</${open.pop()}>`;
  return out;
}
//=============================================================================
const ENTITIES: Record<string, string> = {
  amp: '&',
  lt: '<',
  gt: '>',
  quot: '"',
  apos: "'",
  nbsp: ' ',
};
//=============================================================================
// The text the markup shows, for a picture that draws plain lines: a break or a block starts
// a line, tags go, entities read.
export function controlHtmlPlainText(text: string): string {
  return text
    .replace(/<!--[\s\S]*?-->/g, '')
    .replace(DROPPED_CONTENT, '')
    .replace(/<br\s*\/?>/gi, '\n')
    .replace(/<\/(p|div|li|tr|h[1-6]|blockquote|pre|dt|dd)\s*>/gi, '\n')
    .replace(/<[^>]*>/g, '')
    .replace(/&(#x[0-9a-fA-F]+|#[0-9]+|[a-zA-Z]+);/g, (whole, name: string) => {
      if (name[0] === '#') {
        const code =
          name[1] === 'x' || name[1] === 'X'
            ? parseInt(name.slice(2), 16)
            : parseInt(name.slice(1), 10);
        return Number.isFinite(code) && code > 0 && code <= 0x10ffff
          ? String.fromCodePoint(code)
          : whole;
      }
      return ENTITIES[name.toLowerCase()] ?? whole;
    })
    .replace(/\n+$/, '');
}
//=============================================================================
