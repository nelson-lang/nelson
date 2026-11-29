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
% The automatic limits of a 3D view follow the rule of a 2D ruler, for the length its
% ruler has on the screen: an end goes to the next tick when that pads the data by a
% quarter of its span at most. They follow the view.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
z = peaks(10);
surf(ax, z);
drawnow();
asserts.isequal(ax.XLim, [0 10]);
asserts.isequal(ax.XTick, 0:2:10);
asserts.isequal(ax.YTick, [0 5 10]);
asserts.isapprox(ax.ZLim, [min(z(:)) 10], 1e-12);
asserts.isequal(ax.ZTick, -5:5:10);
% seen from higher, the vertical ruler is shorter and keeps its limits on the data
view(ax, -37.5, 70);
drawnow();
asserts.isapprox(ax.ZLim, [min(z(:)) max(z(:))], 1e-12);
asserts.isequal(ax.ZTick, [-5 0 5]);
view(ax, -37.5, 66);
drawnow();
asserts.isapprox(ax.ZLim, [min(z(:)) 10], 1e-12);
close(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 620 460]);
[x, y, z] = peaks(24);
surf(x, y, z);
view(35, 28);
drawnow();
ax = gca();
asserts.isequal(ax.ZLim, [-8 8]);
asserts.isequal(ax.ZTick, -8:2:8);
view(45, 30);
drawnow();
asserts.isapprox(ax.ZLim, [min(z(:)) 10], 1e-12);
asserts.isequal(ax.ZTick, -5:5:10);
close(f);
%=============================================================================
% {figure size, plot, X limits, X ticks, Z limits, Z ticks}
cases = { ...
  [400 300], @(ax) plot3(ax, [0 1], [0 1], [0 1]), [0 1], [0 0.5 1], [0 1], 0:0.2:1; ...
  [400 300], @(ax) scatter3(ax, [0.1 0.9 0.4 0.7], [0.2 0.8 0.5 0.3], [3 7 12 18]), ...
  [0 1], [0 0.5 1], [0 20], 0:5:20; ...
  [400 300], @(ax) surf(ax, ones(5) * 2), [0 6], 0:2:6, [1 3], 1:0.5:3; ...
  [400 300], @(ax) plot3(ax, [-37 12], [-0.3 0.45], [100 260]), [-40 20], -40:20:20, [100 300], 100:50:300};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [100 100 cases{k, 1}]);
  ax = axes('Parent', f);
  cases{k, 2}(ax);
  drawnow();
  asserts.isapprox(ax.XLim, cases{k, 3}, 1e-12);
  asserts.isapprox(ax.XTick, cases{k, 4}, 1e-12);
  asserts.isapprox(ax.ZLim, cases{k, 5}, 1e-12);
  asserts.isapprox(ax.ZTick, cases{k, 6}, 1e-12);
  close(f);
end
