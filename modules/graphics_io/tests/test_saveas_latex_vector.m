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
% texts, its fraction bar and radical filled shapes. In a PDF, the Greek
% letters and the math symbols are drawn with the Symbol font, and a centered
% or right aligned text is moved back by its width. A character neither font
% has is the outline of its glyph, filled, and the text goes on after it.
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
asserts.istrue(contains(svg, 'font-family="serif" font-style="italic" text-anchor="start">p</text>'));
asserts.istrue(contains(svg, 'font-family="serif" font-style="italic" text-anchor="start">q</text>'));
asserts.istrue(numel(strfind(svg, '<polygon')) > 2);
%=============================================================================
pdf = fileread(pdfFile);
asserts.istrue(contains(pdf, '/BaseFont /Symbol >>'));
asserts.istrue(contains(pdf, '/BaseFont /Times-Italic'));
% alpha, less or equal, infinity, beta, arrow, Omega
symbols = {'(a) Tj', '(\243) Tj', '(\245) Tj', '(b) Tj', '(\256) Tj', '(W) Tj'};
for k = 1:numel(symbols)
  asserts.istrue(contains(pdf, symbols{k}));
end
asserts.isfalse(contains(pdf, '(?) Tj'));
% the tick label 5 is centered under its tick, as in the SVG
svgX = regexp(svg, '<text x="([0-9.]+)" y="[0-9.]+"[^>]*text-anchor="middle">5</text>', 'tokens', 'once');
pdfX = regexp(pdf, '([0-9.-]+) ([0-9.-]+) Tm\n/F[0-9]+ [0-9.]+ Tf \(5\) Tj', 'tokens', 'once');
asserts.isequal(numel(svgX), 1);
asserts.isequal(numel(pdfX), 2);
shift = str2double(svgX{1}) - str2double(pdfX{1});
asserts.istrue(shift > 3 && shift < 12);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', [1 1 1]);
axes(f);
text(0.1, 0.5, '$\hbar + \ell \mapsto x + \mathcal{A}$', 'Interpreter', 'latex', 'FontSize', 20);
pdfFile = [out, '/outline.pdf'];
saveas(f, pdfFile);
close(f);
pdf = fileread(pdfFile);
asserts.isfalse(contains(pdf, '(?) Tj'));
outlines = regexp(pdf, 'q [0-9.e-]+ [0-9.e-]+ [0-9.e-]+ [0-9.e-]+ ([0-9.e-]+) [0-9.e-]+ cm\n', 'tokens');
% the script A, past the basic plane, is an outline too
asserts.isequal(numel(outlines), 4);
asserts.istrue(numel(strfind(pdf, 'f Q')) >= 4);
% the plus and the x are texts placed after the outlines before them
plusX = regexp(pdf, '([0-9.-]+) [0-9.-]+ Tm\n/F[0-9]+ [0-9.]+ Tf \(\+\) Tj', 'tokens', 'once');
asserts.istrue(str2double(plusX{1}) > str2double(outlines{1}{1}));
asserts.istrue(str2double(outlines{2}{1}) > str2double(plusX{1}));
%=============================================================================
