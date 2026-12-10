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
% A log ruler of a 3D view takes the automatic limits and ticks of a 2D ruler as long as it
% is drawn: an end goes to its decade when that pads by a quarter of the span at most, a
% short ruler shows a coarser stride of decades with both ends on ticks, and under a decade
% the ticks are those of a linear ruler.
%=============================================================================
[x, y, z] = peaks(18);
Z = {10.^((z + 7) / 7), 10.^((z + 7) / 3.5), 10.^(z / 4)};
elevations = [20 40 60 80];
expectedLimits = {[1 133.431], [1 1e5], [0.01 100]};
expectedTicks = { ...
  {[1 10 100], [1 10 100], [1 10 100], [1 100]}, ...
  {[1 10 100 1000 1e4 1e5], [1 1e5], [1 1e5], [1 1e5]}, ...
  {[0.01 0.1 1 10 100], [0.01 0.1 1 10 100], [0.01 1 100], [0.01 1 100]}};
for c = 1:numel(Z)
  for k = 1:numel(elevations)
    f = figure('Visible', 'off', 'Position', [100 100 859 517]);
    ax = axes(f);
    surf(ax, x, y, Z{c});
    set(ax, 'ZScale', 'log');
    view(ax, 30, elevations(k));
    drawnow();
    assert_isapprox(ax.ZLim, expectedLimits{c}, 1e-5);
    assert_isapprox(ax.ZTick, expectedTicks{c}{k}, 1e-10);
    close(f);
  end
end
%=============================================================================
% the view of a 3D surface keeps the limits on the data and its decades
views = [-37.5 30; 30 60; -60 10];
Z = {10.^((z + 10) / 10), 1 + 10.^((z + 7) / 7)};
expectedLimits = {[1 100], [1 134.431]};
for c = 1:numel(Z)
  for v = 1:size(views, 1)
    f = figure('Visible', 'off', 'Position', [100 100 859 517]);
    ax = axes(f);
    surf(ax, x, y, Z{c});
    set(ax, 'ZScale', 'log');
    view(ax, views(v, :));
    drawnow();
    assert_isapprox(ax.ZLim, expectedLimits{c}, 1e-5);
    assert_isapprox(ax.ZTick, [1 10 100], 1e-10);
    close(f);
  end
end
%=============================================================================
% under a decade the limits stay on the data and the ticks are linear ones, counted for the
% ruler with the limits chosen
[x, y] = meshgrid(1:10);
D = [2 8; 0.3 0.9; 3 25; 0.4 3];
expectedTicks = { ...
  {2:8, 2:2:8}, ...
  {0.3:0.1:0.9, 0.4:0.2:0.8}, ...
  {5:5:25, 5:5:25}, ...
  {0.5:0.5:3, 1:3}};
elevations = [30 70];
for c = 1:size(D, 1)
  for k = 1:numel(elevations)
    f = figure('Visible', 'off', 'Position', [100 100 859 517]);
    ax = axes(f);
    surf(ax, x, y, logspace(log10(D(c, 1)), log10(D(c, 2)), 10)' * ones(1, 10));
    set(ax, 'ZScale', 'log');
    view(ax, -37.5, elevations(k));
    drawnow();
    assert_isapprox(ax.ZLim, D(c, :), 1e-10);
    assert_isapprox(ax.ZTick, expectedTicks{c}{k}, 1e-10);
    close(f);
  end
end
%=============================================================================
% a short 2D log ruler shows its decades with both ends on ticks
f = figure('Visible', 'off', 'Position', [100 100 500 220]);
ax = axes(f);
ax.FontSize = 10;
semilogy(ax, 1:10, logspace(log10(1.39245), log10(17803.7), 10));
ax.FontSize = 10;
drawnow();
assert_isapprox(ax.YLim, [1 1e5], 1e-10);
assert_isapprox(ax.YTick, [1 1e5], 1e-10);
close(f);
%=============================================================================
