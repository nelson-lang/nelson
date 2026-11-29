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
% Ruler labels of a 3D view: a fractional tick length, the z label past the widest tick
% label as if the ticks were level, and insets and pixel positions read from the viewport
% between whole pixels.
views = [-37.5 30; 30 10; 120 30];
expectedInsets = [46.6945 21.7056 25.6212 0; 44.2438 32.818 27.1961 0; 47.3498 25.1772 20.1072 0];
for k = 1:size(views, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes('Parent', f);
  surf(ax, peaks(10));
  view(ax, views(k, :));
  xlabel(ax, 'x');
  ylabel(ax, 'y');
  zlabel(ax, 'z');
  drawnow();
  set(ax, 'Units', 'pixels');
  asserts.isapprox(ax.TightInset, expectedInsets(k, :), 0, 1e-3);
  close(f);
end
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
surf(ax, peaks(10));
hx = xlabel(ax, 'x');
hy = ylabel(ax, 'y');
hz = zlabel(ax, 'z');
drawnow();
set([hx hy hz], 'Units', 'pixels');
asserts.isapprox(hx.Position(1:2), [288.185 -4.70557], 0, 1e-3);
asserts.isapprox(hy.Position(1:2), [104.962 0.344818], 0, 1e-3);
asserts.isapprox(hz.Position(1:2), [-29.6945 182.601], 0, 1e-3);
asserts.isequal(hx.Rotation, 0);
asserts.isequal(hz.Rotation, 90);
close(f);
%=============================================================================
% the z label follows the font: its gap grows by up to two points from 8 to 10 points
fontSizes = [8 14];
expectedZ = [-18.8278 -36.7611];
for k = 1:numel(fontSizes)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes('Parent', f);
  surf(ax, peaks(10));
  set(ax, 'FontSize', fontSizes(k), 'XTickLabel', {}, 'YTickLabel', {});
  hz = zlabel(ax, 'z');
  drawnow();
  set(hz, 'Units', 'pixels');
  asserts.isapprox(hz.Position(1), expectedZ(k), 0, 1e-3);
  close(f);
end
%=============================================================================
% a projected ruler spans whole pixels: 215.22 pixels for 8 intervals do not hold them
f = figure('Visible', 'off', 'Position', [100 100 800 400]);
ax = axes('Parent', f);
surf(ax, peaks(10));
view(ax, 45, 20);
drawnow();
asserts.isapprox(ax.ZLim, [-6.4100760297833804 10], 1e-12);
asserts.isequal(ax.ZTick, [-5 0 5 10]);
f.Position = [100 100 800 401];
drawnow();
asserts.isequal(ax.ZLim, [-8 8]);
asserts.isequal(ax.ZTick, -8:2:8);
close(f);
%=============================================================================
% a short projected ruler shows four ticks on its data, and pushes one end for three
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
surf(ax, peaks(25) * 3 + 2);
view(ax, -37.5, 80);
drawnow();
asserts.isequal(ax.ZTick, [-10 0 10 20]);
close(f);
f = figure('Visible', 'off', 'Position', [100 100 374 347]);
ax = axes('Parent', f);
surf(ax, peaks(25) * 3 + 2);
view(ax, 35, 14);
drawnow();
asserts.isequal(ax.YLim, [0 25]);
asserts.isequal(ax.YTick, [0 10 20]);
close(f);
%=============================================================================
% the power of ten of the z ruler: set at the whole pixel size of the font, right-aligned a
% point and the growth of the gaps left of the viewport
cases = [8 -3 29.0833; 10 5 33.7188; 11 10 44.1406; 14 -3 51.875; 20 -12 82.5313];
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes('Parent', f);
  plot3(ax, [0 1], [0 1], [0 3] * 10 ^ cases(k, 2));
  set(ax, 'FontSize', cases(k, 1), 'XTickLabel', {}, 'YTickLabel', {});
  drawnow();
  set(ax, 'Units', 'pixels');
  asserts.isapprox(ax.TightInset(1), cases(k, 3), 0, 0.05);
  close(f);
end
%=============================================================================
