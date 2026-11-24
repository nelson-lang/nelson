//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Equations for the exports: MathML for HTML and PDF, Office Math (OMML) for Word.
import katex from 'katex';
import { escXml } from './inline';
//=============================================================================
/** Display-mode MathML of a LaTeX formula; browsers render it without any stylesheet. */
export function latexToMathml(latex: string): string {
  try {
    return katex.renderToString(latex, {
      displayMode: true,
      throwOnError: false,
      output: 'mathml',
    });
  } catch {
    return '';
  }
}
//=============================================================================
/** Word equation paragraph content for a LaTeX formula, or "" when it cannot be converted. */
export function latexToOmml(latex: string): string {
  const html = latexToMathml(latex);
  if (!html || typeof DOMParser === 'undefined') return '';
  const doc = new DOMParser().parseFromString(html, 'text/html');
  const math = doc.querySelector('math');
  if (!math) return '';
  const body = children(math);
  return body ? `<m:oMathPara><m:oMath>${body}</m:oMath></m:oMathPara>` : '';
}
//=============================================================================
const NARY = new Set(['∑', '∏', '∐', '∫', '∬', '∭', '∮', '⋃', '⋂', '⋁', '⋀', '⨁', '⨂']);
const SKIPPED = new Set(['annotation', 'annotation-xml', 'mphantom', 'mspace', 'none']);
//=============================================================================
function elements(node: Element): Element[] {
  return Array.from(node.children);
}
//=============================================================================
function children(node: Element): string {
  const items = elements(node);
  let out = '';
  for (let i = 0; i < items.length; i++) {
    const node = items[i];
    const operator = naryOperator(node);
    if (!operator) {
      out += convert(node);
      continue;
    }
    // A large operator takes the next element as its operand, as Word expects.
    const operand = i + 1 < items.length ? convert(items[++i]) : '';
    out += nary(node, operator, operand);
  }
  return out;
}
//=============================================================================
function arg(node: Element | undefined): string {
  return node ? convert(node) : '';
}
//=============================================================================
function convert(node: Element): string {
  const name = node.localName;
  if (SKIPPED.has(name)) return '';
  const [a, b, c] = elements(node);
  switch (name) {
    case 'mi': {
      const text = node.textContent ?? '';
      const upright = node.getAttribute('mathvariant') === 'normal' || [...text].length > 1;
      return run(text, upright ? '<m:sty m:val="p"/>' : '');
    }
    case 'mn':
    case 'mo':
      return run(node.textContent ?? '', '<m:sty m:val="p"/>');
    case 'mtext':
    case 'ms':
      return run(node.textContent ?? '', '<m:nor/>');
    case 'msup':
      return `<m:sSup><m:e>${arg(a)}</m:e><m:sup>${arg(b)}</m:sup></m:sSup>`;
    case 'msub':
      return `<m:sSub><m:e>${arg(a)}</m:e><m:sub>${arg(b)}</m:sub></m:sSub>`;
    case 'msubsup':
      return `<m:sSubSup><m:e>${arg(a)}</m:e><m:sub>${arg(b)}</m:sub><m:sup>${arg(
        c
      )}</m:sup></m:sSubSup>`;
    case 'mfrac': {
      const bar =
        node.getAttribute('linethickness') === '0px' || node.getAttribute('linethickness') === '0';
      const pr = bar ? '<m:fPr><m:type m:val="noBar"/></m:fPr>' : '';
      return `<m:f>${pr}<m:num>${arg(a)}</m:num><m:den>${arg(b)}</m:den></m:f>`;
    }
    case 'msqrt':
      return `<m:rad><m:radPr><m:degHide m:val="1"/></m:radPr><m:deg/><m:e>${children(
        node
      )}</m:e></m:rad>`;
    case 'mroot':
      return `<m:rad><m:deg>${arg(b)}</m:deg><m:e>${arg(a)}</m:e></m:rad>`;
    case 'mover':
      if (node.getAttribute('accent') === 'true' && b && [...(b.textContent ?? '')].length === 1)
        return `<m:acc><m:accPr><m:chr m:val="${escXml(b.textContent ?? '')}"/></m:accPr><m:e>${arg(
          a
        )}</m:e></m:acc>`;
      return `<m:limUpp><m:e>${arg(a)}</m:e><m:lim>${arg(b)}</m:lim></m:limUpp>`;
    case 'munder':
      return `<m:limLow><m:e>${arg(a)}</m:e><m:lim>${arg(b)}</m:lim></m:limLow>`;
    case 'munderover':
      return `<m:limUpp><m:e><m:limLow><m:e>${arg(a)}</m:e><m:lim>${arg(
        b
      )}</m:lim></m:limLow></m:e><m:lim>${arg(c)}</m:lim></m:limUpp>`;
    case 'mtable':
      return `<m:m>${elements(node)
        .map(
          (row) =>
            `<m:mr>${elements(row)
              .map((cell) => `<m:e>${children(cell)}</m:e>`)
              .join('')}</m:mr>`
        )
        .join('')}</m:m>`;
    default:
      return children(node);
  }
}
//=============================================================================
function run(text: string, props: string): string {
  if (!text) return '';
  return `<m:r>${props ? `<m:rPr>${props}</m:rPr>` : ''}<m:t xml:space="preserve">${escXml(
    text
  )}</m:t></m:r>`;
}
//=============================================================================
// The operator character of a sum, product or integral with limits, or "".
function naryOperator(node: Element): string {
  if (!['munderover', 'munder', 'mover', 'msubsup', 'msub', 'msup'].includes(node.localName))
    return '';
  const base = node.firstElementChild;
  const text = base?.localName === 'mo' ? (base.textContent ?? '').trim() : '';
  return NARY.has(text) ? text : '';
}
//=============================================================================
function nary(node: Element, operator: string, operand: string): string {
  const [, b, c] = elements(node);
  const name = node.localName;
  const lower = name === 'mover' || name === 'msup' ? undefined : b;
  const upper = name === 'mover' || name === 'msup' ? b : c;
  const location = name.startsWith('mu') || name === 'mover' ? 'undOvr' : 'subSup';
  const pr =
    `<m:chr m:val="${escXml(operator)}"/><m:limLoc m:val="${location}"/>` +
    (lower ? '' : '<m:subHide m:val="1"/>') +
    (upper ? '' : '<m:supHide m:val="1"/>');
  return `<m:nary><m:naryPr>${pr}</m:naryPr><m:sub>${arg(lower)}</m:sub><m:sup>${arg(
    upper
  )}</m:sup><m:e>${operand}</m:e></m:nary>`;
}
//=============================================================================
