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
close all
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
h = lightangle(ax, 30, 45);
asserts.istrue(isgraphics(h, 'light'));
asserts.isequal(h.Style, 'infinite');
oldPosition = h.Position;
lightangle(h, 60, 20);
asserts.isfalse(isequal(h.Position, oldPosition));
close(f);
f = figure('Visible', 'off');
ax = axes('Parent', f);
h = lightangle(ax, 45, 30);
asserts.isapprox(h.Position, [0.866025403784439 -0.866025403784439 0.707106781186547], 1e-12);
close(f);
f = figure('Visible', 'off');
f.Position = [100 100 700 520];
ax = axes('Parent', f);
surf(ax, peaks(30));
h = lightangle(ax, 45, 30);
asserts.isapprox(h.Position, [1.10397010829098 -1.10397010829098 0.600925212577331], 1e-12);
view(ax, 35, 28);
drawnow();
% an unscaled screen holds the labels of the z ruler 1.7 % closer: a step of 2 fits
if abs(f.DevicePixelRatio - 1) < 1e-9
  asserts.isequal(ax.ZLim, [-8 10]);
  asserts.isapprox(ax.DataAspectRatio, [5 5 3] / 3, 1e-12);
  asserts.isequal(ax.ZTick, -8:2:10);
else
  asserts.isequal(ax.ZLim, [-10 10]);
  asserts.isapprox(ax.DataAspectRatio, [1.5 1.5 1], 1e-12);
  asserts.isequal(ax.ZTick, -10:5:10);
end
asserts.isapprox(ax.PlotBoxAspectRatio, [1 0.920246455468343 0.836386047732169], 2e-3);
asserts.isequal(ax.XTick, 0:5:30);
asserts.isequal(ax.YTick, 0:10:30);
view(ax, -37.5, 30);
drawnow();
asserts.isequal(ax.ZLim, [-10 10]);
asserts.isapprox(ax.DataAspectRatio, [1.5 1.5 1], 1e-12);
asserts.isapprox(ax.PlotBoxAspectRatio, [1 0.938686276468375 0.844309443386719], 2e-3);
asserts.isequal(ax.XTick, 0:5:30);
asserts.isequal(ax.YTick, 0:10:30);
asserts.isequal(ax.ZTick, -10:5:10);
close all
%=============================================================================
% the direction is stretched by DataAspectRatio and hypot(1/dx, 1/dz)
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot3(ax, [0 10], [0 20], [0 5]);
axis(ax, [0 10 0 20 0 5]);
h = lightangle(ax, 45, 30);
asserts.isapprox(h.Position, [1.36930639376292 -2.73861278752583 0.559016994374947], 1e-12);
lightangle(h, 0, 0);
asserts.isapprox(h.Position, [0 -4.47213595499958 0], 1e-12);
lightangle(h, 135, -20);
asserts.isapprox(h.Position, [1.48578449106818 2.97156898213635 -0.382390145075208], 1e-12);
% at an elevation whose cosine is exactly zero the sine is taken of the raw value
lightangle(h, 10, 90);
asserts.isapprox(h.Position, [0 0 0.99951865573443], 1e-12);
lightangle(h, 10, 89);
asserts.isapprox(h.Position, [0.00677657970203007 -0.0768637865266271 1.11786370675809], 1e-12);
%=============================================================================
% [az, el] = lightangle(h) reads the angles back
set(h, 'Position', [1 2 3]);
[az, el] = lightangle(h);
asserts.isapprox([az, el], [135 76.7373239916952], 1e-12);
lightangle(h, -100, -30);
[az, el] = lightangle(h);
asserts.isapprox([az, el], [260 -30], 1e-12);
set(h, 'Position', [-1 -1 0]);
[az, el] = lightangle(h);
asserts.isapprox([az, el], [-63.434948822922 0], 1e-12);
asserts.checkerror('lightangle(ax)', getString(message('Nelson:lightangle:azimuthAndElevationExpected')));
close all
%=============================================================================
