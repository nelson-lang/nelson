//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it } from 'vitest';
import { controlHtml, controlHtmlPlainText } from '../../src/panels/controlHtml';
import { controlToSvg } from '../../src/panels/figureSvg';
import type { UIControl } from '../../src/rpc/types';
//=============================================================================
describe('controlHtml', () => {
  it('keeps the formatting tags', () => {
    expect(controlHtml('<b>bold</b> and <i>italic</i><br>x<sup>2</sup>')).toBe(
      '<b>bold</b> and <i>italic</i><br>x<sup>2</sup>'
    );
  });
  it('keeps the safe style declarations only', () => {
    expect(
      controlHtml('<span style="color: red; position: fixed; background-color: url(x)">t</span>')
    ).toBe('<span style="color: red">t</span>');
  });
  it('writes a font element as a styled span', () => {
    expect(controlHtml('<font color="blue" size="5">t</font>')).toBe(
      '<span style="color: blue; font-size: x-large">t</span>'
    );
  });
  it('shows a link that goes nowhere', () => {
    expect(controlHtml('<a href="https://example.com" target="_blank">go</a>')).toBe(
      '<span style="color: #0000ee; text-decoration: underline">go</span>'
    );
  });
  it('drops scripts, event attributes and unknown tags', () => {
    expect(
      controlHtml('<script>alert(1)</script><b onclick="x()">a</b><img src=x onerror=y>')
    ).toBe('<b>a</b>');
    expect(controlHtml('<iframe src="x"></iframe>z')).toBe('z');
  });
  it('closes what is left open and escapes stray brackets', () => {
    expect(controlHtml('<b><i>a</b> 1 < 2 & 3 &amp; 4')).toBe(
      '<b><i>a</i></b> 1 &lt; 2 &amp; 3 &amp; 4'
    );
  });
});
//=============================================================================
describe('controlHtmlPlainText', () => {
  it('reads breaks, blocks and entities', () => {
    expect(controlHtmlPlainText('<p>one</p><b>two</b><br/>3 &lt; 4&nbsp;&#960;')).toBe(
      'one\ntwo\n3 < 4\u00a0\u03c0'
    );
  });
  it('draws the shown text in the picture of a label', () => {
    const label: UIControl = {
      handle: 1,
      style: 'text',
      text: '<b>Hello</b>',
      x: 0,
      y: 0,
      w: 100,
      h: 20,
      data: { interpreter: 'html' },
    } as UIControl;
    const svg = controlToSvg(label);
    expect(svg).toContain('>Hello</text>');
    expect(svg).not.toContain('&lt;b&gt;');
  });
});
//=============================================================================
