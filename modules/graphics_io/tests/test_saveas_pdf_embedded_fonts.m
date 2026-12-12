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
% A PDF file carries the faces its texts are drawn with: each one is a composite
% font of glyph numbers over a TrueType font cut down to the glyphs used, so the
% page looks the same on a machine without the fonts, and its texts can be copied.
addpath([modulepath('graphics_io'), '/tests/helpers']);
out = [tempdir(), 'saveas_pdf_embedded_fonts'];
if ~isfolder(out)
  mkdir(out);
end
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', [1 1 1]);
plot(1:10, (1:10).^2);
title('Title é €');
ylabel('Bold label', 'FontWeight', 'bold');
text(2, 50, 'Serif italic', 'FontName', 'Times New Roman', 'FontAngle', 'italic');
pdfFile = [out, '/embedded.pdf'];
saveas(f, pdfFile);
close(f);
%=============================================================================
fid = fopen(pdfFile, 'rb');
pdf = fread(fid, Inf, 'uint8=>char')';
fclose(fid);
pdf(pdf == char(0)) = char(1);
% no standard font left to the reader
asserts.isfalse(contains(pdf, '/Subtype /Type1'));
asserts.isfalse(contains(pdf, '/Helvetica'));
% one composite font, its descendant, descriptor and font file per face
types = numel(strfind(pdf, '/Subtype /Type0'));
asserts.istrue(types >= 3);
asserts.isequal(numel(strfind(pdf, '/Subtype /CIDFontType2')), types);
asserts.isequal(numel(strfind(pdf, '/Type /FontDescriptor')), types);
asserts.isequal(numel(strfind(pdf, '/FontFile2 ')), types);
asserts.isequal(numel(strfind(pdf, '/Encoding /Identity-H')), types);
asserts.isequal(numel(strfind(pdf, '/CIDToGIDMap /Identity')), types);
% a subset is named after six capital letters, each face its own
names = regexp(pdf, '/FontName /([A-Z]{6})\+([A-Za-z0-9-]+)', 'tokens');
asserts.isequal(numel(names), types);
tags = cellfun(@(c) c{1}, names, 'UniformOutput', false);
faces = cellfun(@(c) c{2}, names, 'UniformOutput', false);
asserts.isequal(numel(unique(tags)), types);
asserts.isequal(numel(unique(faces)), types);
asserts.istrue(any(contains(faces, 'Bold')));
asserts.istrue(any(contains(faces, 'Italic')));
% the font files hold few glyphs: much smaller than the faces once compressed
lengths = regexp(pdf, '/Length (\d+) /Length1 (\d+) /Filter /FlateDecode', 'tokens');
asserts.isequal(numel(lengths), types);
for k = 1:numel(lengths)
  asserts.istrue(str2double(lengths{k}{1}) < str2double(lengths{k}{2}) / 2);
end
% the texts read back through the maps of the fonts
texts = pdf_page_texts(pdfFile);
shown = {texts.text};
asserts.istrue(any(strcmp(shown, 'Title é €')));
asserts.istrue(any(strcmp(shown, 'Bold label')));
asserts.istrue(any(strcmp(shown, 'Serif italic')));
asserts.istrue(any(strcmp(shown, '100')));
% the widths of the descendant fonts are in thousandths of the em
widths = regexp(pdf, '/W \[(\d+) \[(\d+)\]', 'tokens', 'once');
asserts.istrue(str2double(widths{2}) > 0 && str2double(widths{2}) < 2000);
%=============================================================================
% a text with no glyph in the page is no font
f = figure('Visible', 'off');
ax = axes(f);
axis(ax, 'off');
pdfFile = [out, '/empty.pdf'];
saveas(f, pdfFile);
close(f);
pdf = fileread(pdfFile);
asserts.isfalse(contains(pdf, '/Font'));
%=============================================================================
