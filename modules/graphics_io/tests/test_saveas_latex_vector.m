%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A 'latex' title exported as SVG and PDF stays vector: its glyphs are serif
% texts, its fraction bar and radical filled shapes. In a PDF, the texts are
% drawn with the embedded faces of the figure, Greek letters and math symbols
% included, and a centered or right aligned text is moved back by its width.
% A character the face lacks is the outline of its glyph, filled, and the text
% goes on after it.
addpath([modulepath('graphics_io'), '/tests/helpers']);
%=============================================================================
out = [tempdir(), 'saveas_latex_vector'];
if ~isfolder(out)
  mkdir(out);
end
f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', [1 1 1]);
plot(1:10);
title('$\frac{p}{q}+\sqrt{w}+\alpha \leq \infty$', 'Interpreter', 'latex', 'FontSize', 20);
xlabel('\beta \rightarrow \Omega');
svgFile = [out, '/latex.svg'];
pdfFile = [out, '/latex.pdf'];
saveas(f, svgFile);
saveas(f, pdfFile);
close(f);
%=============================================================================
svg = fileread(svgFile);
asserts.istrue(contains(svg, 'font-family="Liberation Serif, serif" font-style="italic" text-anchor="start">p</text>'));
asserts.istrue(contains(svg, 'font-family="Liberation Serif, serif" font-style="italic" text-anchor="start">q</text>'));
asserts.istrue(contains(svg, 'data:font/ttf;base64,'));
asserts.istrue(numel(strfind(svg, '<polygon')) > 2);
%=============================================================================
pdf = fileread(pdfFile);
asserts.istrue(contains(pdf, '/Subtype /CIDFontType2'));
asserts.istrue(contains(pdf, '/FontFile2'));
asserts.isfalse(contains(pdf, '/Subtype /Type1'));
texts = pdf_page_texts(pdfFile);
shown = [texts.text];
% p, q, alpha, less or equal, infinity in the title, beta and Omega in the label
symbols = {'p', 'q', char(945), char(8804), char(8734), char(946), char(937)};
for k = 1:numel(symbols)
  asserts.istrue(contains(shown, symbols{k}));
end
% the tick label 5 is centered under its tick, as in the SVG
svgX = regexp(svg, '<text x="([0-9.]+)" y="[0-9.]+"[^>]*text-anchor="middle">5</text>', 'tokens', 'once');
asserts.isequal(numel(svgX), 1);
five = texts(strcmp({texts.text}, '5'));
asserts.isequal(numel(five), 2);
% the tick label of the x axis is the lower one
[~, lowest] = min([five.y]);
five = five(lowest);
shift = str2double(svgX{1}) - five.x;
asserts.istrue(shift > 3 && shift < 12);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', [1 1 1]);
% no tick labels, the only texts are those of the formula
ax = axes(f);
axis(ax, 'off');
text(0.1, 0.5, '$\hbar + \ell \mapsto x + \mathcal{A}$', 'Interpreter', 'latex', 'FontSize', 20);
pdfFile = [out, '/outline.pdf'];
saveas(f, pdfFile);
close(f);
pdf = fileread(pdfFile);
texts = pdf_page_texts(pdfFile);
% Fonts may outline one of the symbols on systems without that glyph.
scriptA = native2unicode(uint8([240 157 146 156]), 'UTF-8');
shown = {texts.text};
asserts.istrue(numel(shown) >= 5);
asserts.isequal(nnz(strcmp(shown, '+')), 2);
asserts.istrue(any(strcmp(shown, 'x')));
asserts.istrue(any(strcmp(shown, char(8463))) || any(strcmp(shown, char(8467))) || ...
  any(strcmp(shown, scriptA)));
% The maps-to arrow, and any glyph missing from the installed faces, is outlined.
outlines = regexp(pdf, 'q [0-9.e-]+ [0-9.e-]+ [0-9.e-]+ [0-9.e-]+ ([0-9.e-]+) [0-9.e-]+ cm\n', 'tokens');
asserts.istrue(numel(outlines) >= 1);
asserts.istrue(contains(pdf, 'f Q'));
% each text and the outline are placed after what comes before them
x = [texts.x];
asserts.istrue(all(diff(x) > 0));
%=============================================================================
