%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
% <--ADV-CLI MODE-->
%=============================================================================
% a fixed data aspect ratio reads as given; the plot box takes the shape of the data
% in those units, and the limits stay aligned on the ticks of the smaller box
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10);
daspect(ax, [4 2 8]);
drawnow();
assert_isequal(ax.DataAspectRatio, [4 2 8]);
assert_isapprox(ax.PlotBoxAspectRatio, [10 18 1], 1e-10);
assert_isequal([ax.XLim, ax.YLim], [0 10 1 10]);
daspect(ax, [1 1 1]);
drawnow();
assert_isapprox(ax.PlotBoxAspectRatio, [5 4.5 1], 1e-10);
assert_isequal([ax.XLim, ax.YLim], [0 10 1 10]);
daspect(ax, [1 2 1]);
drawnow();
assert_isapprox(ax.PlotBoxAspectRatio, [4.5 2.5 1], 1e-10);
assert_isequal([ax.XLim, ax.YLim], [1 10 0 10]);
close(f);
%=============================================================================
% a limit set by hand, and a plot box set by hand
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10);
set(ax, 'XLim', [0 20], 'DataAspectRatio', [1 1 1]);
drawnow();
assert_isapprox(ax.PlotBoxAspectRatio, [10 5 1], 1e-10);
assert_isequal(ax.YLim, [0 10]);
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10);
pbaspect(ax, [2 1 1]);
drawnow();
assert_isapprox(ax.DataAspectRatio, [2.25 5 1], 1e-10);
assert_isequal([ax.XLim, ax.YLim], [1 10 0 10]);
close(f);
%=============================================================================
% both ratios fixed in 2-D: an automatic axis grows about the center of its data, the
% hidden Z included, to the scale the box and the data units set
cases = {'none', 'ylim', 'xlim', 'both', 'zdata'};
expected = {[-3.5 14.5 1 10 -4.5 4.5 2 1 1], [-3.5 14.5 1 10 -4.5 4.5 2 1 1], ...
  [0 30 -2 13 -7.5 7.5 2 1 1], [0 30 1 10 -1 1 15 4.5 1], [-3.5 14.5 1 10 -3.95 5.05 2 1 1]};
for k = 1:numel(cases)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  if strcmp(cases{k}, 'zdata')
    plot3(ax, 1:10, 1:10, 0.1 * (1:10));
    view(ax, 2);
  else
    plot(ax, 1:10);
  end
  daspect(ax, [1 1 1]);
  pbaspect(ax, [2 1 1]);
  if any(strcmp(cases{k}, {'ylim', 'both'}))
    ylim(ax, [1 10]);
  end
  if any(strcmp(cases{k}, {'xlim', 'both'}))
    xlim(ax, [0 30]);
  end
  drawnow();
  % with both visible limits given, the box reads their shape in data units
  assert_isapprox([ax.XLim, ax.YLim, ax.ZLim, ax.PlotBoxAspectRatio], expected{k}, 1e-10);
  close(f);
end
%=============================================================================
% 'axis equal' in 2-D keeps the hidden Z on its automatic limits
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10);
axis(ax, 'equal');
drawnow();
assert_isapprox(ax.XLim, [-0.205521 11.2055], 1e-4);
assert_isequal(ax.YLim, [1 10]);
assert_isequal(ax.ZLim, [-1 1]);
assert_isapprox(ax.PlotBoxAspectRatio, [5.70552 4.5 1], 1e-5);
close(f);
% the ticks are those of the limits drawn, not of the data
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10);
daspect(ax, [1 1 1]);
pbaspect(ax, [2 1 1]);
drawnow();
assert_isequal(ax.XTick, -2:2:14);
ax = subplot(2, 2, 1, 'Parent', f);
plot(ax, 1:10);
daspect(ax, [1 1 1]);
pbaspect(ax, [2 1 1]);
title(ax, 'subplot');
drawnow();
assert_isequal(ax.XLim, [-3.5 14.5]);
assert_isequal(ax.XTick, [0 5 10]);
assert_isequal(ax.YTick, 2:2:10);
close(f);
%=============================================================================
% 'axis equal' with Y stretched: the hidden Z stretches as much
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
t = 0:0.01:6.28;
plot(ax, t, cos(t));
axis(ax, 'equal');
drawnow();
assert_isapprox(ax.YLim, [-2.47655 2.47655], 1e-5);
assert_isapprox(ax.ZLim, [-2.47655 2.47655], 1e-5);
assert_isapprox(ax.PlotBoxAspectRatio, [1.26789 1 1], 1e-5);
close(f);
%=============================================================================
% in 3-D, the limits a fixed data aspect ratio leaves are those of the ticks
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
surf(ax, peaks(20));
daspect(ax, [4 2 8]);
drawnow();
assert_isequal(ax.DataAspectRatio, [4 2 8]);
assert_isapprox(ax.PlotBoxAspectRatio, [2.87427 5.74854 1], 1e-5);
assert_isequal([ax.XLim, ax.YLim], [0 20 0 20]);
assert_isapprox(ax.ZLim, [-6.3605 7.55607], 1e-4);
daspect(ax, [1 1 1]);
drawnow();
assert_isapprox(ax.PlotBoxAspectRatio, [1.22246 1.22246 1], 1e-5);
assert_isapprox(ax.ZLim, [-6.3605 10], 1e-4);
daspect(ax, [1 1 3]);
drawnow();
assert_isapprox(ax.PlotBoxAspectRatio, [4.31141 4.31141 1], 1e-5);
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
surf(ax, peaks(20));
pbaspect(ax, [1 1 0.5]);
drawnow();
% a given plot box reads its data units with the Z unit set to 1
assert_isapprox(ax.DataAspectRatio, [0.611228 0.611228 1], 1e-5);
assert_isequal([ax.XLim, ax.YLim], [0 20 0 20]);
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot3(ax, 1:10, (1:10).^2, sqrt(1:10));
daspect(ax, [1 10 1]);
drawnow();
assert_isapprox(ax.PlotBoxAspectRatio, [4.62475 4.62475 1], 1e-5);
assert_isequal([ax.XLim, ax.YLim], [0 10 0 100]);
assert_isapprox(ax.ZLim, [1 sqrt(10)], 1e-10);
close(f);
%=============================================================================
% 'axis equal' keeps the limits on the data in 3-D
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
surf(ax, peaks(20));
axis(ax, 'equal');
drawnow();
assert_isequal([ax.XLim, ax.YLim], [1 20 1 20]);
assert_isapprox(ax.PlotBoxAspectRatio, [1.36528 1.36528 1], 1e-5);
close(f);
%=============================================================================
% both ratios fixed ('axis vis3d'): the limits grow from the data extent about its
% center, and stay there however often the axes are drawn
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
surf(ax, peaks(20));
axis(ax, 'vis3d');
drawnow();
assert_isequal([ax.XLim, ax.YLim], [1 20 1 20]);
assert_isapprox(ax.ZLim, [-7.17345 8.36902], 1e-5);
view(ax, 30, 40);
drawnow();
assert_isapprox(ax.ZLim, [-7.17345 8.36902], 1e-5);
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10);
axis(ax, 'vis3d');
drawnow();
drawnow();
assert_isequal(ax.YLim, [1 10]);
assert_isequal(ax.ZLim, [-1 1]);
assert_istrue(ax.XLim(1) >= 0 && ax.XLim(2) <= 11);
close(f);
%=============================================================================
