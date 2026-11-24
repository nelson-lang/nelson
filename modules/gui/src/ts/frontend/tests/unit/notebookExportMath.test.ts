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
import { latexToOmml } from '../../src/notebook/export/math';
//=============================================================================
describe('Notebook export: Word equations', () => {
  it('converts fractions, roots and scripts to Office Math', () => {
    const omml = latexToOmml('\\frac{a}{\\sqrt{b}} + x_i^2');
    expect(omml.startsWith('<m:oMathPara><m:oMath>')).toBe(true);
    expect(omml).toContain('<m:f><m:num>');
    expect(omml).toContain('<m:rad><m:radPr><m:degHide m:val="1"/>');
    expect(omml).toContain('<m:sSubSup>');
  });

  it('turns a sum with limits into an n-ary operator with its operand', () => {
    const omml = latexToOmml('\\sum_{i=1}^{n} i');
    expect(omml).toContain('<m:chr m:val="∑"/>');
    expect(omml).toMatch(
      /<m:e><m:r>(<m:rPr>.*?<\/m:rPr>)?<m:t xml:space="preserve">i<\/m:t><\/m:r><\/m:e><\/m:nary>/
    );
  });

  it('writes upright function names and italic variables', () => {
    const omml = latexToOmml('\\sin x');
    expect(omml).toContain('<m:rPr><m:sty m:val="p"/></m:rPr><m:t xml:space="preserve">sin</m:t>');
    expect(omml).toContain('<m:r><m:t xml:space="preserve">x</m:t></m:r>');
  });
});
//=============================================================================
