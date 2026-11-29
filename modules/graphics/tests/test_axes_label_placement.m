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
% The tick labels and the label of a 2D ruler keep the same gaps, in pixels, to the plot
% box whatever the size of the figure.
%=============================================================================
sizes = [560 420; 1100 800; 320 240];
xGaps = zeros(size(sizes, 1), 2);
yGaps = zeros(size(sizes, 1), 2);
for k = 1:size(sizes, 1)
  f = figure('Visible', 'off', 'Position', [50 50 sizes(k, :)], 'Color', [1 1 1]);
  ax = axes('Parent', f, 'XColor', [0.85 0.85 0.85], 'YColor', [0.85 0.85 0.85], 'Box', 'off', 'FontSize', 10);
  xlabel(ax, 'HHHH', 'Color', [0 0 0], 'FontSize', 11);
  drawnow();
  xGaps(k, :) = inkGaps(f, ax, sizes(k, :), 2);
  xlabel(ax, '');
  ylabel(ax, 'HHHH', 'Color', [0 0 0], 'FontSize', 11);
  drawnow();
  yGaps(k, :) = inkGaps(f, ax, sizes(k, :), 1);
  close(f);
end
% the ink of the x label starts about 25 pixels under the box, the y label 32 pixels left
assert_istrue(all(xGaps(:, 1) > 21 & xGaps(:, 1) < 30));
assert_istrue(all(yGaps(:, 1) > 28 & yGaps(:, 1) < 37));
assert_istrue(max(xGaps(:, 1)) - min(xGaps(:, 1)) <= 1.5);
% the plot box and the label are each drawn on whole pixels
assert_istrue(max(yGaps(:, 1)) - min(yGaps(:, 1)) <= 2);
%=============================================================================
% without tick labels the label comes close to its ruler
f = figure('Visible', 'off', 'Position', [50 50 560 420], 'Color', [1 1 1]);
ax = axes('Parent', f, 'XColor', [0.85 0.85 0.85], 'YColor', [0.85 0.85 0.85], 'Box', 'off', 'XTick', [], 'YTick', []);
xlabel(ax, 'HHHH', 'Color', [0 0 0]);
drawnow();
bare = inkGaps(f, ax, [560 420], 2);
assert_istrue(bare(1) > 4 && bare(1) < 12);
close(f);
%=============================================================================
% the label follows its ruler to the other side of the box
f = figure('Visible', 'off', 'Position', [50 50 560 420], 'Color', [1 1 1]);
ax = axes('Parent', f, 'XColor', [0.85 0.85 0.85], 'YColor', [0.85 0.85 0.85], 'Box', 'off');
ax.YAxisLocation = 'right';
ax.XAxisLocation = 'top';
hy = ylabel(ax, 'HHHH', 'Color', [0 0 0]);
hx = xlabel(ax, 'HHHH', 'Color', [0 0 0]);
drawnow();
assert_isequal(hy.Rotation, 90);
assert_isequal(hy.HorizontalAlignment, 'center');
assert_isequal(hy.VerticalAlignment, 'top');
assert_isequal(hx.Rotation, 0);
assert_isequal(hx.HorizontalAlignment, 'center');
assert_isequal(hx.VerticalAlignment, 'bottom');
xlabel(ax, '');
drawnow();
right = inkGaps(f, ax, [560 420], 3);
assert_istrue(right(1) > 28 && right(1) < 37);
ylabel(ax, '');
xlabel(ax, 'HHHH', 'Color', [0 0 0]);
drawnow();
above = inkGaps(f, ax, [560 420], 4);
assert_istrue(above(1) > 22 && above(1) < 31);
close(f);
%=============================================================================
% [near far] distance of the dark ink to one side of the plot box (1 left, 2 bottom,
% 3 right, 4 top), in figure pixels
function gaps = inkGaps(f, ax, figureSize, side)
  frame = getframe(f);
  cdata = frame.cdata;
  scale = size(cdata, 2) / figureSize(1);
  [rows, cols] = find(all(cdata < 110, 3));
  assert_isfalse(isempty(rows));
  units = ax.Units;
  set(ax, 'Units', 'pixels');
  p = ax.Position;
  set(ax, 'Units', units);
  inkLeft = (min(cols) - 1) / scale;
  inkRight = max(cols) / scale;
  inkTop = (size(cdata, 1) - min(rows) + 1) / scale;
  inkBottom = (size(cdata, 1) - max(rows)) / scale;
  boxLeft = p(1) - 1;
  boxBottom = p(2) - 1;
  switch side
    case 1
      gaps = [boxLeft - inkRight, boxLeft - inkLeft];
    case 2
      gaps = [boxBottom - inkTop, boxBottom - inkBottom];
    case 3
      gaps = [inkLeft - (boxLeft + p(3)), inkRight - (boxLeft + p(3))];
    case 4
      gaps = [inkBottom - (boxBottom + p(4)), inkTop - (boxBottom + p(4))];
  end
end
%=============================================================================
