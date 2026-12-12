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
% A text with VerticalAlignment 'baseline' puts its baseline on the anchor at
% every size: the bottom of capitals stays on the same pixel row.
bottoms = zeros(1, 4);
sizes = [8 10 14 24];
for k = 1:numel(sizes)
  [~, bottoms(k)] = textInkBox(150, 100, 'HIH', 'Helvetica', sizes(k));
end
assert_isequal(bottoms, repmat(bottoms(1), 1, 4));
%=============================================================================
% Moving the anchor by a fraction of a pixel moves the drawn text by whole
% pixels: the glyphs are drawn the same, so the ink keeps its fractional centre.
fractions = zeros(1, 5);
for k = 1:5
  [~, ~, centre] = textInkBox(150 + (k - 1) * 0.25, 100, 'HIH', 'Helvetica', 10);
  fractions(k) = centre - floor(centre);
end
assert_isapprox(fractions, repmat(fractions(1), 1, 5), 0.02);
%=============================================================================
function [left, bottom, centre] = textInkBox(x, y, txt, fontName, fontSize)
  f = figure('Visible', 'off', 'Position', [100 100 400 200], 'Color', 'w');
  cleanup = onCleanup(@() close(f)); %#ok<NLS0004>
  ax = axes(f, 'Units', 'pixels', 'Position', [1 1 400 200], 'Visible', 'off', 'XLim', [0 400], 'YLim', [0 200]);
  text(ax, x, y, txt, 'FontName', fontName, 'FontSize', fontSize, 'VerticalAlignment', 'baseline', 'Color', 'k');
  frame = getframe(f);
  darkness = 255 - double(min(frame.cdata, [], 3));
  [h, w] = size(darkness);
  ink = darkness > 128;
  columns = find(any(ink, 1));
  rows = find(any(ink, 2));
  left = columns(1);
  bottom = h - rows(end);
  centre = sum((1:w) .* sum(darkness, 1)) / sum(darkness(:));
end
%=============================================================================
