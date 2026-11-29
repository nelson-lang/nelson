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
% In a 3D view the title sits just above the plot box (Position), centred on it, whatever
% the camera; the plot box makes room for a large title or for a subtitle.
%=============================================================================
figureSize = [560 420];
views = {[-37.5 30], [45 60], [120 20], [0 0]};
gaps = zeros(numel(views), 1);
for k = 1:numel(views)
  f = figure('Visible', 'off', 'Position', [100 100 figureSize], 'Color', [1 1 1]);
  ax = axes('Parent', f);
  surf(ax, peaks(10));
  view(ax, views{k}(1), views{k}(2));
  title(ax, 'HHH');
  drawnow();
  [bottomGap, topGap, centreOffset] = titleInk(f, ax, figureSize);
  % the ink starts a few pixels above the box (the descent of the font and a small gap)
  assert_istrue(bottomGap > 2 && bottomGap < 10);
  assert_istrue(topGap < 0.075 * figureSize(2));
  assert_istrue(abs(centreOffset) <= 3);
  gaps(k) = bottomGap;
  close(f);
end
% the same place for every camera
assert_istrue(max(gaps) - min(gaps) <= 1.5);
%=============================================================================
% a large title stays in the frame and the plot box leaves it its room
f = figure('Visible', 'off', 'Position', [100 100 figureSize], 'Color', [1 1 1]);
ax = axes('Parent', f);
surf(ax, peaks(10));
title(ax, 'HHH', 'FontSize', 30);
drawnow();
[bottomGap, topGap] = titleInk(f, ax, figureSize);
ax.Units = 'pixels';
topMargin = figureSize(2) - (ax.Position(2) - 1 + ax.Position(4));
assert_istrue(topMargin > 0.075 * figureSize(2) + 10);
assert_istrue(bottomGap > 2 && topGap < topMargin);
close(f);
%=============================================================================
% a title over a subtitle: two lines above the box
f = figure('Visible', 'off', 'Position', [100 100 figureSize], 'Color', [1 1 1]);
ax = axes('Parent', f);
surf(ax, peaks(10));
title(ax, 'HHH');
subtitle(ax, 'HHH');
drawnow();
[bottomGap, topGap] = titleInk(f, ax, figureSize);
assert_istrue(bottomGap > 2 && bottomGap < 10);
assert_istrue(topGap > 25 && topGap < 45);
close(f);
%=============================================================================
% dark ink above the plot box: distance of its bottom and of its top to the box top, and
% offset of its centre from the box centre, in figure pixels
function [bottomGap, topGap, centreOffset] = titleInk(f, ax, figureSize)
  frame = getframe(f);
  cdata = frame.cdata;
  scale = size(cdata, 2) / figureSize(1);
  units = ax.Units;
  set(ax, 'Units', 'pixels');
  p = ax.Position;
  set(ax, 'Units', units);
  boxTop = size(cdata, 1) / scale - (p(2) - 1 + p(4));
  dark = all(cdata < 100, 3);
  rowsAbove = floor(boxTop * scale) - 2;
  % the middle of the box only: tick labels can reach above the box at its ends
  first = round((p(1) - 1 + p(3) / 4) * scale);
  last = round((p(1) - 1 + 3 * p(3) / 4) * scale);
  [rows, cols] = find(dark(1:rowsAbove, first:last));
  assert_isfalse(isempty(rows));
  bottomGap = boxTop - max(rows) / scale;
  topGap = boxTop - (min(rows) - 1) / scale;
  centreOffset = (first - 1 + (min(cols) - 1 + max(cols)) / 2) / scale - (p(1) - 1 + p(3) / 2);
end
%=============================================================================
