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
% A tick shorter than half a pixel is not drawn (same as the reference).
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Units', 'pixels', 'Position', [50 50 300 200], 'XLim', [0 1], 'YLim', [0 1], ...
  'XTick', 0.5, 'YTick', [], 'XTickLabel', {''}, 'Box', 'off', 'TickDir', 'in');
ax.TickLength = [0 0];
img = getframe(f).cdata;
gray = double(sum(img, 3)) / 3;
assert_isfalse(tickAboveAxis(gray));
ax.TickLength = [0.001 0.001];
img = getframe(f).cdata;
gray = double(sum(img, 3)) / 3;
assert_isfalse(tickAboveAxis(gray));
ax.TickLength = [0.02 0.02];
img = getframe(f).cdata;
gray = double(sum(img, 3)) / 3;
assert_istrue(tickAboveAxis(gray));
delete(f);
%=============================================================================
function found = tickAboveAxis(gray)
  % the x axis is the lowest band of drawn rows (two antialiased rows on a scaled screen);
  % a tick is a drawn pixel two rows above the band, mid-way
  rows = find(sum(gray < 200, 2) > 100);
  axisTop = rows(end);
  while any(rows == axisTop - 1)
    axisTop = axisTop - 1;
  end
  columns = round(size(gray, 2) / 2) + (-3:3);
  found = any(gray(axisTop - 2, columns) < 200);
end
%=============================================================================
