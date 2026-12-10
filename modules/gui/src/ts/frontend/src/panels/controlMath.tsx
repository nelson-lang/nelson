//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import katex from 'katex';
import 'katex/dist/katex.min.css';
import { controlHtml } from './controlHtml';
//=============================================================================
// The text of a label or a button with the 'tex' or 'latex' interpreter, set as math
// like the reference: 'tex' sets the whole text as math, 'latex' the parts between
// $...$ (in a line) and $$...$$ (displayed), the rest in the text font. A part that
// does not read is shown as its source in red.
//=============================================================================
interface MathPart {
  source: string;
  math: boolean;
  display: boolean;
}
//=============================================================================
function latexParts(text: string): MathPart[] {
  const parts: MathPart[] = [];
  const re = /\$\$([\s\S]+?)\$\$|\$([^$]+?)\$/g;
  let last = 0;
  for (let m = re.exec(text); m; m = re.exec(text)) {
    if (m.index > last) {
      parts.push({ source: text.slice(last, m.index), math: false, display: false });
    }
    const display = m[1] !== undefined;
    parts.push({ source: display ? m[1] : m[2], math: true, display });
    last = m.index + m[0].length;
  }
  if (last < text.length) parts.push({ source: text.slice(last), math: false, display: false });
  return parts;
}
//=============================================================================
function escapeHtml(text: string): string {
  return text.replace(/[&<>"']/g, (c) => `&#${c.charCodeAt(0)};`);
}
//=============================================================================
// a part that does not read is shown as its source in red; a fraction in a line keeps
// the size of its line, as in the reference
function renderPart(tex: string, display: boolean, source = tex): string {
  try {
    return katex.renderToString(tex, {
      displayMode: display,
      throwOnError: true,
      strict: 'ignore',
      trust: false,
      macros: display ? {} : { '\\frac': '\\dfrac' },
    });
  } catch {
    return `<span style="color:#ff0000">${escapeHtml(source)}</span>`;
  }
}
//=============================================================================
// characters a \text{} group writes with a command
function escapeText(text: string): string {
  return text.replace(/[{}$&%#~\\]/g, (c) => {
    if (c === '~') return '\\textasciitilde{}';
    if (c === '\\') return '\\textbackslash{}';
    return `\\${c}`;
  });
}
//=============================================================================
// A line of 'tex' markup as math: letters and digits stay upright text and a space is
// half an em, as the 'tex' interpreter draws them; commands (Greek letters, symbols,
// modifiers) and scripts are math.
function texMarkupToMath(line: string): string {
  let out = '';
  let plain = '';
  const flush = () => {
    if (plain) out += `\\text{${escapeText(plain)}}`;
    plain = '';
  };
  for (let k = 0; k < line.length; k++) {
    const c = line[k];
    if (c === '\\') {
      const name = /^[A-Za-z]+/.exec(line.slice(k + 1));
      if (name) {
        flush();
        out += `\\${name[0]} `;
        k += name[0].length;
      } else if (k + 1 < line.length) {
        // \{ \} \_ \^ \\ draw the character itself
        const literal = line[++k];
        plain += literal;
      } else {
        plain += c;
      }
    } else if (c === '^' || c === '_') {
      flush();
      out += c;
      const next = line[k + 1];
      // a script of one character
      if (next !== undefined && next !== '{' && next !== '\\') {
        out += `{\\text{${escapeText(next)}}}`;
        k++;
      }
    } else if (c === '{' || c === '}') {
      flush();
      out += c;
    } else if (c === ' ') {
      // a space is half an em, and each one counts
      flush();
      out += '\\enspace ';
    } else {
      plain += c;
    }
  }
  flush();
  return out;
}
//=============================================================================
// HTML of the text; null when the interpreter leaves the text as it is
export function controlMathHtml(text: string, interpreter: string | undefined): string | null {
  if (interpreter === 'tex') {
    return text
      .split('\n')
      .map((line) => renderPart(texMarkupToMath(line), false, line))
      .join('<br>');
  }
  if (interpreter !== 'latex') return null;
  return latexParts(text)
    .map((part) => {
      if (part.math) return renderPart(part.source, part.display);
      // text outside math: a command there does not read, as in the reference
      const tex = `\\text{${part.source.replace(/[{}]/g, (c) => `\\${c}`)}}`;
      return renderPart(tex, false, part.source);
    })
    .join('');
}
//=============================================================================
export function ControlText({
  text,
  interpreter,
}: {
  text: string;
  interpreter: string | undefined;
}): JSX.Element {
  if (interpreter === 'html') {
    // the markup is rebuilt from what the 'html' interpreter allows, never passed on
    return (
      <span
        className="figure-uicontrol__html"
        dangerouslySetInnerHTML={{ __html: controlHtml(text) }}
      />
    );
  }
  const html = controlMathHtml(text, interpreter);
  if (html === null) return <>{text}</>;
  // KaTeX output is generated here from the text, never taken as markup
  return <span className="figure-uicontrol__math" dangerouslySetInnerHTML={{ __html: html }} />;
}
//=============================================================================
