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
% Red block at data y in [6 9] (center 7.5) inside YLim [0 10].
f = figure('Visible', 'off', 'Position', [100 100 300 300], 'Color', 'w');
ax = axes('Parent', f, 'Position', [0.1 0.1 0.8 0.8]);
p = patch(ax, [1 9 9 1], [6 6 9 9], [1 0 0], 'EdgeColor', 'none');
set(ax, 'XLim', [0 10], 'YLim', [0 10]);
assert_red_center(f, 'row', 1 - 0.75);
set(ax, 'YDir', 'reverse');
asserts.isequal(get(ax, 'YDir'), 'reverse');
assert_red_center(f, 'row', 0.75);
%=============================================================================
% Limits of a reversed ruler change after a first render (zoom).
set(ax, 'YLim', [0 30]);
assert_red_center(f, 'row', 7.5 / 30);
set(ax, 'YDir', 'normal');
assert_red_center(f, 'row', 1 - 7.5 / 30);
%=============================================================================
% Same orientation in a saved image.
set(ax, 'YLim', [0 10], 'YDir', 'reverse');
pngFile = [tempdir(), 'test_axes_dir_reverse_patch_render.png'];
saveas(f, pngFile);
img = imread(pngFile);
delete(pngFile);
[rows, ~] = find(red_mask(img));
asserts.isfalse(isempty(rows));
asserts.istrue(mean(rows) > size(img, 1) / 2);
%=============================================================================
% Reversed x ruler: block at x in [1 3] (center 2) inside XLim [0 10].
set(p, 'XData', [1 3 3 1]', 'YData', [2 2 8 8]');
set(ax, 'YDir', 'normal', 'XDir', 'reverse');
assert_red_center(f, 'col', 1 - 0.2);
set(ax, 'XDir', 'normal');
assert_red_center(f, 'col', 0.2);
close(f);
%=============================================================================
% Log ruler: block at y in [100 1000] inside YLim [1 1000] fills the top third.
f = figure('Visible', 'off', 'Position', [100 100 300 300], 'Color', 'w');
ax = axes('Parent', f, 'Position', [0.1 0.1 0.8 0.8]);
patch(ax, [1 9 9 1], [100 100 1000 1000], [1 0 0], 'EdgeColor', 'none');
set(ax, 'XLim', [0 10], 'YLim', [1 1000], 'YScale', 'log');
assert_red_center(f, 'row', 1 / 6);
set(ax, 'YDir', 'reverse');
assert_red_center(f, 'row', 5 / 6);
close(f);
%=============================================================================
% Other objects drawn as filled faces follow the reversed ruler too.
kinds = {'fill', 'rectangle', 'bar', 'histogram', 'histogram2', 'boxchart'};
for k = 1:numel(kinds)
  f = figure('Visible', 'off', 'Position', [100 100 300 300], 'Color', 'w');
  ax = axes('Parent', f, 'Position', [0.1 0.1 0.8 0.8]);
  hold(ax, 'on');
  switch kinds{k}
    case 'fill'
      fill(ax, [1 9 9 1], [6 6 9 9], 'r', 'EdgeColor', 'none');
    case 'rectangle'
      rectangle(ax, 'Position', [1 6 8 3], 'FaceColor', 'r', 'EdgeColor', 'none');
    case 'bar'
      bar(ax, [4 6], [9 9], 'FaceColor', 'r', 'EdgeColor', 'none', 'BaseValue', 6);
    case 'histogram'
      histogram(ax, 'BinEdges', [6 9], 'BinCounts', 9, 'FaceColor', 'r', 'EdgeColor', 'none', ...
        'FaceAlpha', 1, 'Orientation', 'horizontal');
    case 'histogram2'
      histogram2(ax, 'XBinEdges', [1 9], 'YBinEdges', [6 9], 'BinCounts', 5, 'DisplayStyle', 'tile', ...
        'EdgeColor', 'none');
      colormap(ax, [1 0 0; 1 0 0]);
    case 'boxchart'
      boxchart(ax, 5 * ones(5, 1), [6 7 7.5 8 9]', 'BoxFaceColor', 'r', 'BoxFaceAlpha', 1, ...
        'WhiskerLineColor', 'r', 'BoxWidth', 4);
  end
  set(ax, 'XLim', [0 10], 'YLim', [0 10], 'YDir', 'reverse');
  assert_red_center(f, 'row', 0.75);
  close(f);
end
%=============================================================================
function mask = red_mask(img)
  mask = img(:, :, 1) > 200 & img(:, :, 2) < 80 & img(:, :, 3) < 80;
end
%=============================================================================
function assert_red_center(f, direction, fraction)
  % fraction is the expected red center inside the axes box, from its top or left edge.
  drawnow();
  img = getframe(f).cdata;
  [rows, cols] = find(red_mask(img));
  asserts.isfalse(isempty(rows));
  if strcmp(direction, 'row')
    extent = size(img, 1);
    expected = extent * (0.1 + 0.8 * fraction);
    actual = mean(rows);
  else
    extent = size(img, 2);
    expected = extent * (0.1 + 0.8 * fraction);
    actual = mean(cols);
  end
  asserts.isapprox(actual, expected, 0, 0.05 * extent);
end
%=============================================================================
