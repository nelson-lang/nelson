//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// @vitest-environment node
// (fflate only recognizes its own Uint8Array in the node realm.)
import { describe, it, expect } from 'vitest';
import { unzipSync, strFromU8 } from 'fflate';
import {
  blocksToDocx,
  blocksToHtml,
  blocksToIpynb,
  blocksToMarkdown,
  ipynbToBlocks,
} from '../../src/notebook/exporters';
import { controlToText, controlView } from '../../src/notebook/export/controls';
import { inlineRuns, runsToHtml, runsToMarkdown } from '../../src/notebook/export/inline';
//=============================================================================
const styled = [
  { type: 'text', text: 'bold', styles: { bold: true } },
  { type: 'text', text: ' and ', styles: {} },
  { type: 'text', text: 'x<1', styles: { code: true } },
  { type: 'text', text: ' ', styles: {} },
  {
    type: 'link',
    href: 'https://nelson-lang.github.io',
    content: [{ type: 'text', text: 'site', styles: {} }],
  },
];
//=============================================================================
const report = [
  { type: 'heading', props: { level: 4 }, content: 'Deep' },
  { type: 'paragraph', content: styled },
  { type: 'slider', props: { label: 'Gain', varName: 'k', value: 2.5, min: 0, max: 10 } },
  { type: 'rangeslider', props: { label: 'Band', varName: 'b', low: 2, high: 8, min: 0, max: 10 } },
  { type: 'checkbox', props: { label: 'Grid', varName: 'g', checked: true } },
  {
    type: 'dropdown',
    props: { label: 'Shape', varName: 's', value: 'sq', options: 'sin,sq', labels: 'Sine,Square' },
  },
  { type: 'colorpicker', props: { label: 'Color', varName: 'c', value: '#d95319' } },
  { type: 'runbutton', props: { caption: 'Go' } },
  { type: 'checkListItem', props: { checked: true }, content: 'done' },
  { type: 'checkListItem', props: { checked: false }, content: 'todo' },
  {
    type: 'table',
    content: {
      type: 'tableContent',
      headerRows: 1,
      rows: [{ cells: [['a'], ['b|c']] }, { cells: [['1'], ['2']] }],
    },
  },
  {
    type: 'codecell',
    props: { code: 'secret = 1', output: 'ans = 1\n', errorMsg: 'boom', figures: '[]' },
  },
];
//=============================================================================
describe('Notebook export: styled text', () => {
  it('keeps bold, code and links in HTML and Markdown', () => {
    const runs = inlineRuns(styled);
    expect(runsToHtml(runs)).toBe(
      '<strong>bold</strong> and <code>x&lt;1</code> <a href="https://nelson-lang.github.io">site</a>'
    );
    expect(runsToMarkdown(runs)).toBe('**bold** and `x<1` [site](https://nelson-lang.github.io)');
  });
});
//=============================================================================
describe('Notebook export: controls', () => {
  it('freezes each control at its value', () => {
    const slider = controlView(report[2])!;
    expect(slider.thumbs).toEqual([0.25]);
    expect(slider.value).toBe('2.50');
    expect(controlView(report[3])!.thumbs).toEqual([0.2, 0.8]);
    expect(controlView(report[5])!.value).toBe('Square');
    expect(controlView({ type: 'paragraph' })).toBeNull();
  });

  it('draws a text slider bar for formats without HTML', () => {
    const text = controlToText(controlView(report[2])!)
      .map((p) => p.text)
      .join('');
    expect(text).toMatch(/^Gain k {2}0 ━+●─+ 10 {2}= 2\.50$/);
  });

  it('renders controls like the notebook in HTML, without run buttons', () => {
    const html = blocksToHtml(report);
    expect(html).toContain('<div class="x-thumb" style="left:25.0%"></div>');
    expect(html).toContain('<span class="x-check is-on">');
    expect(html).toContain('Square<span class="x-caret">');
    expect(html).toContain('<span class="x-swatch" style="background:#d95319"></span>');
    expect(html).not.toContain('Go');
  });
});
//=============================================================================
describe('Notebook export: HTML report', () => {
  it('renders headings, checklists, tables, errors and print rules', () => {
    const html = blocksToHtml(report, { title: 'My <doc>' });
    expect(html).toContain('<title>My &lt;doc&gt;</title>');
    expect(html).toContain('<h4>Deep</h4>');
    expect(html).toContain(
      '<ul class="x-checklist"><li class="is-done">done</li><li>todo</li></ul>'
    );
    expect(html).toContain('<tr><th>a</th><th>b|c</th></tr><tr><td>1</td><td>2</td></tr>');
    expect(html).toContain('<pre class="nls-error">Error: boom</pre>');
    expect(html).toContain('@media print');
  });

  it('renders equations as MathML', () => {
    const html = blocksToHtml([{ type: 'equation', props: { latex: 'x^2' } }]);
    expect(html).toContain('<math');
    expect(html).toContain('<msup>');
  });

  it('drops the code but keeps the results in a report without code', () => {
    const html = blocksToHtml(report, { includeCode: false });
    expect(html).not.toContain('secret');
    expect(html).toContain('ans = 1');
  });

  it('translates the error prefix', () => {
    const html = blocksToHtml(report, {
      translate: (k) => (k === 'Error: %1' ? 'Erreur : %1' : k),
    });
    expect(html).toContain('Erreur : boom');
  });
});
//=============================================================================
describe('Notebook export: Markdown', () => {
  it('writes task lists, GFM tables, controls and errors', () => {
    const md = blocksToMarkdown(report);
    expect(md).toContain('#### Deep');
    expect(md).toContain('- [x] done\n- [ ] todo');
    expect(md).toContain('| a | b\\|c |\n| --- | --- |\n| 1 | 2 |');
    expect(md).toContain('- [x] **Grid** `g`');
    expect(md).toContain('**Gain** `k`');
    expect(md).toContain('```text\nError: boom\n```');
  });
});
//=============================================================================
describe('Notebook export: Word', () => {
  const files = unzipSync(blocksToDocx(report, { title: 'Report' }));
  const xml = strFromU8(files['word/document.xml']);

  it('ships styles, numbering and the document title', () => {
    expect(Object.keys(files)).toEqual(
      expect.arrayContaining(['word/styles.xml', 'word/numbering.xml', 'docProps/core.xml'])
    );
    expect(strFromU8(files['docProps/core.xml'])).toContain('<dc:title>Report</dc:title>');
    expect(xml).toContain('<w:pStyle w:val="Heading4"/>');
  });

  it('writes styled runs, external hyperlinks, tables and check boxes', () => {
    expect(xml).toContain('<w:b/>');
    expect(xml).toMatch(/<w:hyperlink r:id="rIdLink1">/);
    expect(strFromU8(files['word/_rels/document.xml.rels'])).toContain(
      'Target="https://nelson-lang.github.io" TargetMode="External"'
    );
    expect(xml).toContain('<w:tbl>');
    expect(xml).toContain('<w:tblHeader/>');
    expect(xml).toContain('☑ ');
  });

  it('writes controls as styled paragraphs and errors in their own style', () => {
    expect(xml).toContain('<w:pStyle w:val="NelsonControl"/>');
    expect(xml).toContain('●');
    expect(xml).toContain('<w:color w:val="D95319"/>');
    expect(xml).toContain('<w:pStyle w:val="NelsonError"/>');
  });

  it('follows the report without code option', () => {
    const plain = strFromU8(
      unzipSync(blocksToDocx(report, { includeCode: false }))['word/document.xml']
    );
    expect(plain).not.toContain('secret');
    expect(plain).toContain('ans = 1');
  });

  it('drops control characters that would make the XML unreadable', () => {
    const doc = [
      { type: 'codecell', props: { code: 'x', output: 'a\u001b[0mb\tc', figures: '[]' } },
    ];
    const out = strFromU8(unzipSync(blocksToDocx(doc))['word/document.xml']);
    expect(out).toContain('a[0mb\tc');
    expect(out).not.toContain('\u001b');
  });

  it('restarts the numbering of each numbered list', () => {
    const doc = [
      { type: 'numberedListItem', content: 'a' },
      { type: 'paragraph', content: 'break' },
      { type: 'numberedListItem', content: 'b' },
    ];
    const out = unzipSync(blocksToDocx(doc));
    const numbering = strFromU8(out['word/numbering.xml']);
    expect(numbering).toContain('<w:num w:numId="2">');
    expect(numbering).toContain('<w:num w:numId="3">');
  });
});
//=============================================================================
describe('Notebook export: Jupyter', () => {
  it('restores controls and rich text from the cell metadata', () => {
    const back = ipynbToBlocks(blocksToIpynb(report))!;
    const slider = back.find((b) => b.type === 'slider');
    expect(slider.props).toMatchObject({ varName: 'k', value: 2.5 });
    expect(back.find((b) => b.type === 'paragraph').content).toEqual(styled);
    expect(back.find((b) => b.type === 'table')).toBeTruthy();
    const code = back.find((b) => b.type === 'codecell');
    expect(code.props.errorMsg).toBe('boom');
  });

  it('parses the Markdown again when the cell was edited in Jupyter', () => {
    const nb = JSON.parse(blocksToIpynb(report));
    nb.cells[0].source = ['## Edited\n', '- [x] task\n', '$$\n', 'x^2\n', '$$'];
    const back = ipynbToBlocks(JSON.stringify(nb))!;
    expect(back.slice(0, 3)).toEqual([
      { type: 'heading', props: { level: 2 }, content: 'Edited' },
      { type: 'checkListItem', props: { checked: true }, content: 'task' },
      { type: 'equation', props: { latex: 'x^2' } },
    ]);
  });

  it('writes errors as nbformat error outputs', () => {
    type Output = { output_type: string; evalue?: string };
    const nb: { cells: { cell_type: string; outputs?: Output[] }[] } = JSON.parse(
      blocksToIpynb(report)
    );
    const code = nb.cells.find((c) => c.cell_type === 'code');
    expect(code?.outputs?.some((o) => o.output_type === 'error' && o.evalue === 'boom')).toBe(true);
  });
});
//=============================================================================
