//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, it, expect } from 'vitest';
import { controlMathHtml } from '../../src/panels/controlMath';
//=============================================================================
describe('text of a label or a button set as math', () => {
  it('leaves the text as it is without a tex or latex interpreter', () => {
    expect(controlMathHtml('$x^2$', undefined)).toBeNull();
    expect(controlMathHtml('$x^2$', 'none')).toBeNull();
    expect(controlMathHtml('<b>x</b>', 'html')).toBeNull();
  });
  it('sets the math between dollars, a fraction at the size of its line', () => {
    const html = controlMathHtml('ratio $\\frac{a}{b}$', 'latex')!;
    expect(html).toContain('class="katex"');
    expect(html).toContain('mfrac');
    // \frac in a line is set as \dfrac: its parts keep the size of the line
    expect(html).not.toContain('sizing reset-size6 size3');
    expect(html).toContain('ratio');
  });
  it('sets displayed math between double dollars', () => {
    expect(controlMathHtml('$$\\sum_{i=1}^n i$$', 'latex')).toContain('katex-display');
  });
  it('shows a part that does not read as its source in red', () => {
    const html = controlMathHtml('$\\mathbb{R}$ \\unknown', 'latex')!;
    expect(html).toContain('<span style="color:#ff0000"> \\unknown</span>');
    expect(html).toContain('mathbb');
  });
  it('keeps the letters of tex upright, its Greek letters and scripts as math', () => {
    const html = controlMathHtml('x^2 + \\alpha_0', 'tex')!;
    expect(html).toContain('class="mord text"');
    expect(html).toContain('msupsub');
    expect(html).toContain('α');
    expect(html).not.toContain('mathnormal">x');
  });
  it('makes each space of tex half an em', () => {
    const html = controlMathHtml('a  b', 'tex')!;
    expect(html.match(/margin-right:0.5em/g)?.length).toBe(2);
  });
  it('escapes the text of tex', () => {
    const html = controlMathHtml('\\{a\\} 50% & <b>', 'tex')!;
    expect(html).not.toContain('<b>');
    expect(html).toContain('{');
    expect(html).toContain('%');
  });
});
//=============================================================================
