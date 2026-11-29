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
% A contour plot keeps its axes tight to its data: contour, contourf and contour3 set the
% limit methods of the three rulers to 'tight', their modes stay automatic, and the limits
% span the grid (and the data of contour3), not only the lines drawn.
%=============================================================================
drawers = {@contour, @contourf, @contour3};
for k = 1:numel(drawers)
  f = figure('Visible', 'off', 'Position', [100 100 560 470]);
  z = peaks(20);
  drawers{k}(z);
  drawnow();
  ax = gca();
  asserts.isequal(ax.XLimitMethod, 'tight');
  asserts.isequal(ax.YLimitMethod, 'tight');
  asserts.isequal(ax.ZLimitMethod, 'tight');
  asserts.isequal(ax.XLimMode, 'auto');
  asserts.isequal(ax.XTickMode, 'auto');
  asserts.isequal(ax.XLim, [1 20]);
  asserts.isequal(ax.YLim, [1 20]);
  if k == 3
    asserts.isapprox(ax.ZLim, [min(z(:)) max(z(:))], 1e-12);
    asserts.isequal(ax.XTick, [5 10 15 20]);
  else
    asserts.isequal(ax.XTick, 2:2:20);
  end
  close(f);
end
%=============================================================================
% held on top of a line, the limit methods are tight too
f = figure('Visible', 'off', 'Position', [100 100 560 470]);
plot(1:5);
hold on;
contour(peaks(20));
ax = gca();
asserts.isequal(ax.XLimitMethod, 'tight');
asserts.isequal(ax.XLim, [1 20]);
close(f);
