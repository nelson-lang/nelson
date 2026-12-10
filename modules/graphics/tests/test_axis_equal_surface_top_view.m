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
% A top view given a data aspect ratio takes the depth limits of a view tilted from it.
set(groot, 'DefaultFigurePosition', [338 144 859 517]);
f = figure('Visible', 'off');
[x, y] = meshgrid(3:12, 2:8);
Z = [0 0.5; 0.1 3.3; 2 30; 5 35; 0 28; 1 4.2; 0 0.83; 0 0.17; 0 13.917; 10 40];
expectedZLim = [0 0.5; 0 4; 0 30; 0 40; 0 28; 1 4.2; 0 1; 0 0.2; 0 13.917; 10 40];
for k = 1:size(Z, 1)
  clf(f);
  ax = axes(f);
  surf(ax, x, y, Z(k, 1) + (Z(k, 2) - Z(k, 1)) * (x - 3) / 9);
  view(ax, 2);
  ax.DataAspectRatio = [1 1 1];
  asserts.isapprox(ax.ZLim, expectedZLim(k, :), 1e-12, 1e-12);
  asserts.isequal(ax.XLim, [3 12]);
  asserts.isequal(ax.ZLimMode, 'auto');
end
%=============================================================================
% 'axis equal' on a top view of a surface keeps the limits automatic: the plot box takes
% the shape the data aspect ratio gives, stretched to the axes, and each limit is sized
% on the data in that box.
expectedLimits = [2.76012 12.2399 2 8 0 0.5; 2.76012 12.2399 2 8 -0.3 3.7; ...
  2.76012 12.2399 2 8 1 31; 2.76012 12.2399 2 8 0 40; 2.76012 12.2399 2 8 0 28; ...
  2.76012 12.2399 2 8 1 4.2];
expectedRatio = [18.96 12 1; 2.3699 1.5 1; 1.58 1 5; 1.58 1 6.6667; 1.58 1 4.6667; ...
  2.9624 1.875 1];
for k = 1:size(expectedLimits, 1)
  clf(f);
  ax = axes(f);
  surf(ax, x, y, Z(k, 1) + (Z(k, 2) - Z(k, 1)) * (x - 3) / 9);
  view(ax, 2);
  axis(ax, 'equal');
  asserts.isapprox([ax.XLim ax.YLim ax.ZLim], expectedLimits(k, :), 1e-4, 1e-4);
  asserts.isapprox(ax.PlotBoxAspectRatio, expectedRatio(k, :), 1e-4);
  asserts.isequal({ax.XLimMode, ax.YLimMode, ax.ZLimMode}, {'auto', 'auto', 'auto'});
  asserts.isequal({ax.DataAspectRatioMode, ax.PlotBoxAspectRatioMode}, {'manual', 'manual'});
end
%=============================================================================
% peaks: the y range of the automatic limits is kept, centred on the data
clf(f);
ax = axes(f);
surf(ax, peaks(20));
view(ax, 2);
axis(ax, 'equal');
asserts.isapprox([ax.XLim ax.YLim], [-5.29962 26.2996 0.5 20.5], 1e-4, 1e-4);
asserts.isapprox(ax.PlotBoxAspectRatio, [2.2706 1.4371 1], 1e-4);
% a narrow axes stretches the box upwards
clf(f);
ax = axes(f);
surf(ax, peaks(20));
view(ax, 2);
ax.Position = [0.2 0.2 0.3 0.6];
axis(ax, 'equal');
asserts.isapprox([ax.XLim ax.YLim], [0.5 20.5 -1.5373 22.537], 1e-4, 1e-3);
asserts.isapprox(ax.PlotBoxAspectRatio, [1.4371 1.7299 1], 1e-4);
% tight limits keep the box the data aspect ratio gives
clf(f);
ax = axes(f);
surf(ax, peaks(20));
view(ax, 2);
axis(ax, 'tight');
axis(ax, 'equal');
asserts.isapprox([ax.XLim ax.YLim], [1 20 1 20], 0, 1e-12);
asserts.isapprox(ax.PlotBoxAspectRatio, [1.3653 1.3653 1], 1e-4);
% a plot box given by hand ('axis vis3d') is the one stretched
clf(f);
ax = axes(f);
surf(ax, peaks(20));
view(ax, 2);
axis(ax, 'vis3d');
axis(ax, 'equal');
asserts.isapprox([ax.XLim ax.YLim ax.ZLim], [-4.50964 25.5096 1 20 -8.90222 10.0978], 1e-4, 1e-4);
asserts.isapprox(ax.PlotBoxAspectRatio, [1.58 1 1], 1e-4);
% lines: the smaller of the x and y sides goes to the shorter side of the axes, and the
% hidden Z of the line follows the scale of the data without setting it
X = {[2 12], [1 20], [2 12], [0 100], [0 3]};
Y = {[2 8], [1 20], [2 3], [0 3], [0 10]};
expectedLimits = [2 12 1.8354 8.1646 -1.0549 1.0549; -4.5096 25.51 1 20 -0.95 0.95; ...
  2 12 -0.66463 5.6646 -6.3293 6.3293; 0 100 -30.146 33.146 -21.098 21.098; ...
  -6.3998 9.3998 0 10 -3.3333 3.3333];
expectedRatio = [4.7399 3 1; 15.8 10 1; 1.58 1 2; 2.3699 1.5 1; 2.3699 1.5 1];
for k = 1:numel(X)
  clf(f);
  ax = axes(f);
  plot(ax, X{k}, Y{k});
  axis(ax, 'equal');
  asserts.isapprox([ax.XLim ax.YLim ax.ZLim], expectedLimits(k, :), 1e-4, 1e-3);
  asserts.isapprox(ax.PlotBoxAspectRatio, expectedRatio(k, :), 1e-4);
  asserts.isequal({ax.XLimMode, ax.YLimMode, ax.ZLimMode}, {'auto', 'auto', 'auto'});
end
% a narrow axes puts the smaller side across
clf(f);
ax = axes(f);
plot(ax, [2 12], [2 8]);
ax.Position = [0.2 0.2 0.3 0.6];
axis(ax, 'equal');
asserts.isapprox([ax.XLim ax.YLim ax.ZLim], [2 12 -1.0186 11.019 -1.6667 1.6667], 1e-4, 1e-3);
asserts.isapprox(ax.PlotBoxAspectRatio, [3 3.6112 1], 1e-4);
% both ratios given by hand: the hidden Z of a line does not set the scale
ratios = {[15.8 10 1], [15.8 10 2], [3 3 1], [10 10 1]};
expectedLimits = [-4.51 25.51 1 20 -0.95 0.95; -4.51 25.51 1 20 -1.9 1.9; ...
  1 20 1 20 -3.1667 3.1667; 1 20 1 20 -0.95 0.95];
for k = 1:numel(ratios)
  clf(f);
  ax = axes(f);
  plot(ax, [1 20], [1 20]);
  ax.DataAspectRatio = [1 1 1];
  ax.PlotBoxAspectRatio = ratios{k};
  asserts.isapprox([ax.XLim ax.YLim ax.ZLim], expectedLimits(k, :), 1e-4, 1e-3);
end
% depth limits of a top view given a data aspect ratio: each end goes to a multiple of the
% largest round step the span holds when that pads it by less than a quarter of the span,
% and both stay on data either side of zero; a view near the top, whose z ruler is too
% short for four ticks, takes the same limits
Z = [0.2 0.7; 2 7; 0.1 0.9; 0.15 1.05; 0.3 1.3; 3 13; 4 9; 1.2 3.7; 0.5 1.7; ...
  0.6 1.4; 1.1 8.1; -6.4 -0.3; -6.4 3; -0.3 0.3];
expectedZLim = [0.2 0.7; 2 7; 0 1; 0 1.05; 0.3 1.3; 3 13; 4 10; 1.2 4; 0.5 1.7; ...
  0.5 1.5; 0 8.1; -6.4 0; -6.4 3; -0.3 0.3];
for e = [90 89.99 84]
  for k = 1:size(Z, 1)
    clf(f);
    ax = axes(f);
    surf(ax, x, y, Z(k, 1) + (Z(k, 2) - Z(k, 1)) * (x - 3) / 9);
    view(ax, 0, e);
    ax.DataAspectRatio = [1 1 1];
    asserts.isapprox(ax.ZLim, expectedZLim(k, :), 1e-12, 1e-12);
  end
end
% a longer z ruler takes the usual limits of a 3-D view
clf(f);
ax = axes(f);
surf(ax, x, y, 3 + 10 * (x - 3) / 9);
view(ax, 0, 80);
ax.DataAspectRatio = [1 1 1];
asserts.isapprox(ax.ZLim, [3 15], 1e-12, 1e-12);
close(f);
%=============================================================================
