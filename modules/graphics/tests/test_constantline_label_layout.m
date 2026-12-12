%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% xline and yline labels: the label takes the line color while LabelColorMode is auto,
% sits inside the axes next to the line, and breaks the line when it is set on it.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 300], 'Color', 'w');
ax = axes(f, 'Position', [0.1 0.1 0.8 0.8], 'XLim', [0 10], 'YLim', [0 10], ...
  'XTick', [], 'YTick', [], 'Box', 'off', 'XColor', 'none', 'YColor', 'none');
h = xline(ax, 5, 'Color', 'r', 'Label', 'MMMM', 'FontSize', 14);
assert_isequal(h.LabelColor, [1 0 0]);
assert_isequal(h.LabelColorMode, 'auto');
assert_isequal(h.ColorMode, 'manual');
h.LabelColor = 'b';
assert_isequal(h.LabelColorMode, 'manual');
h.Color = 'g';
assert_isequal(h.LabelColor, [0 0 1]);
assert_isequal(yline(ax, 2).ColorMode, 'auto');
delete(findobj(ax, 'Type', 'constantline'));
%=============================================================================
% default: turned along the line, at its top, to its right
h = xline(ax, 5, 'Color', 'r', 'Label', 'MMMM', 'FontSize', 14, 'Alpha', 1);
[lineColumn, labelColumns, labelRows, height] = redPixels(f);
assert_istrue(all(labelColumns > lineColumn));
assert_istrue(max(labelRows) < 0.5 * height);
assert_istrue(min(labelRows) > 0.1 * height);
%=============================================================================
% to the left of the line, at its bottom
h.LabelHorizontalAlignment = 'left';
h.LabelVerticalAlignment = 'bottom';
[lineColumn, labelColumns, labelRows, height] = redPixels(f);
assert_istrue(all(labelColumns < lineColumn));
assert_istrue(min(labelRows) > 0.5 * height);
assert_istrue(max(labelRows) < 0.9 * height);
%=============================================================================
% on the line: the line stops around the label
h.LabelVerticalAlignment = 'middle';
h.LabelHorizontalAlignment = 'right';
beside = lineRows(f);
h.LabelHorizontalAlignment = 'center';
h.LabelOrientation = 'horizontal';
h.Label = '';
whole = lineRows(f);
h.Label = '..';
onLine = lineRows(f);
assert_isequal(beside, whole);
assert_istrue(onLine < whole - 10);
close(f);
%=============================================================================
function [lineColumn, labelColumns, labelRows, height] = redPixels(f)
  img = getframe(f).cdata;
  height = size(img, 1);
  red = isRed(img);
  counts = sum(red, 1);
  [~, lineColumn] = max(counts);
  red(:, lineColumn + (-1:1)) = false;
  [labelRows, labelColumns] = find(red);
  assert_istrue(numel(labelRows) > 20);
end
%=============================================================================
function n = lineRows(f)
  % rows where the column of the line is red, the label being two small dots
  img = getframe(f).cdata;
  red = isRed(img);
  [~, lineColumn] = max(sum(red, 1));
  n = nnz(red(:, lineColumn));
end
%=============================================================================
function red = isRed(img)
  rgb = double(img);
  red = rgb(:, :, 1) > 150 & rgb(:, :, 2) < 120 & rgb(:, :, 3) < 120;
end
%=============================================================================
