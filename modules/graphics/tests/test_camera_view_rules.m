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
% the expected values are those of the default figure of a 1536x864 screen
set(groot, 'DefaultFigurePosition', [338 144 859 517]);
% View follows a camera posed by hand: direction (position - target) ./ DataAspectRatio,
% rounded to 1/1024 degree
f = figure('Visible', 'off');
surf(peaks(20));
ax = gca();
axis(ax, [0 20 0 20 -10 10]);
campos(ax, [30 -40 50]);
drawnow();
asserts.isequal(ax.View, [21.8017578125 42.8759765625]);
campos(ax, [7 -3 11]);
drawnow();
asserts.isequal(ax.View, [-12.994140625 39.5048828125]);
close(f);
%=============================================================================
% a view from a vector: azimuth in (-180, 180]
f = figure('Visible', 'off');
surf(peaks(20));
ax = gca();
view(ax, [1 -1 0]);
asserts.isapprox(ax.View, [45 0], 1e-12);
view(ax, [-1 -1 1]);
asserts.isapprox(ax.View, [-45 35.2643896827547], 1e-12);
close(f);
%=============================================================================
% view(2) gives the whole camera back to the view
actions = {@(ax) campos(ax, [30 -40 50]), @(ax) camtarget(ax, [5 5 0]), ...
  @(ax) camup(ax, [1 0 0]), @(ax) camorbit(ax, 10, 5)};
for k = 1:numel(actions)
  f = figure('Visible', 'off');
  surf(peaks(20));
  ax = gca();
  actions{k}(ax);
  view(ax, 2);
  asserts.isequal({ax.CameraPositionMode, ax.CameraTargetMode, ax.CameraUpVectorMode}, {'auto', 'auto', 'auto'});
  close(f);
end
%=============================================================================
% a new view gives the camera back; the same view changes nothing, even for a camera
% placed by hand
kept = {{'manual', 'auto', 'auto'}, {'auto', 'manual', 'auto'}, ...
  {'auto', 'auto', 'manual'}, {'manual', 'auto', 'manual'}};
for k = 1:numel(actions)
  f = figure('Visible', 'off');
  surf(peaks(20));
  ax = gca();
  actions{k}(ax);
  drawnow();
  current = ax.View;
  view(ax, current(1), current(2));
  asserts.isequal({ax.CameraPositionMode, ax.CameraTargetMode, ax.CameraUpVectorMode}, kept{k});
  view(ax, 60, 20);
  asserts.isequal({ax.CameraPositionMode, ax.CameraTargetMode, ax.CameraUpVectorMode}, {'auto', 'auto', 'auto'});
  actions{k}(ax);
  view(ax, 3);
  asserts.isequal({ax.CameraPositionMode, ax.CameraTargetMode, ax.CameraUpVectorMode}, {'auto', 'auto', 'auto'});
  close(f);
end
%=============================================================================
% setting View gives the camera back, but not a view angle set by hand
f = figure('Visible', 'off');
surf(peaks(20));
ax = gca();
camlookat(ax);
set(ax, 'View', [20 30]);
modes = {ax.CameraPositionMode, ax.CameraTargetMode, ax.CameraUpVectorMode, ax.CameraViewAngleMode};
asserts.isequal(modes, {'auto', 'auto', 'auto', 'manual'});
close(f);
%=============================================================================
% a view angle set by hand stops the box stretching to fill the axes
f = figure('Visible', 'off');
surf(peaks(20));
ax = gca();
camva(ax, 12);
drawnow();
asserts.isapprox(ax.PlotBoxAspectRatio, [1 1 1], 1e-12);
% the rulers take the limits of their projected length in that box
asserts.isapprox(ax.DataAspectRatio, [1.222456348545732 1.222456348545732 1], 1e-9);
asserts.isapprox(ax.ZLim, [-6.360502380140239 10], 1e-9);
close(f);
%=============================================================================
% a rolled camera stretches the box along its own screen axes
f = figure('Visible', 'off');
surf(peaks(20));
ax = gca();
camroll(ax, 30);
drawnow();
asserts.isapprox(ax.CameraUpVector, [0.739369528163902 0.0438411053177116 0.671871013147025], 1e-9);
close(f);
% the rulers are measured on the turned screen: their limits, ticks and the box readout
rolls = {60, [0.744452 0.937172 1], [-6.3605 10], -5:5:10; ...
  90, [0.732604 0.763093 1], [-6.3605 10], -5:5:10; ...
  -45, [1 0.73742 0.90612], [-8 8], -8:2:8};
for k = 1:size(rolls, 1)
  f = figure('Visible', 'off');
  surf(peaks(20));
  ax = gca();
  camroll(ax, rolls{k, 1});
  drawnow();
  asserts.isapprox(ax.PlotBoxAspectRatio, rolls{k, 2}, 1e-5);
  asserts.isapprox(ax.ZLim, rolls{k, 3}, 1e-4);
  asserts.isequal(ax.ZTick, rolls{k, 4});
  asserts.isequal([ax.XLim, ax.YLim], [0 20 0 20]);
  close(f);
end
%=============================================================================
% campan and camroll turn in the space scaled by the data aspect ratio
f = figure('Visible', 'off');
surf(peaks(20));
ax = gca();
camtarget(ax, [10 10 0]);
campos(ax, [10 -40 20]);
camup(ax, [0 0 1]);
campan(ax, 10, 5);
asserts.isapprox(camtarget(ax), [19.0277305937879 11.1988043889561 3.56233574807142], 1e-9);
asserts.isapprox(camup(ax), [0.0797820792785053 0.452466655743486 0.930000858585859], 1e-9);
campan(ax, -5, 8, 'camera');
asserts.isapprox(camtarget(ax), [14.6509788606167 14.1615744754686 9.5725824182171], 1e-9);
asserts.isapprox(camup(ax), [0.0659500303016625 0.28670575810547 0.971909593086889], 1e-9);
camroll(ax, 30);
asserts.isapprox(camup(ax), [0.625399044257538 0.175043887190346 0.760418090920417], 1e-9);
asserts.isapprox(campos(ax), [10 -40 20], 1e-12);
close(f);
%=============================================================================
% camlookat aims at the centre of the data, backs off along the same direction
% and holds the view angle
f = figure('Visible', 'off');
[X, Y] = meshgrid(0:1, 0:2);
surf(X, Y, X + Y);
ax = gca();
axis(ax, 'equal');
view(ax, 3);
camlookat(ax);
asserts.isapprox(camtarget(ax), [0.5 1 1.5], 1e-12);
asserts.isapprox(campos(ax), [-9.5336006749626 -12.0760429805679 11.015882207031], 1e-3);
asserts.isapprox(camva(ax), 11.2821488295154, 1e-9);
asserts.isequal(ax.CameraViewAngleMode, 'manual');
close(f);
%=============================================================================
% a manual view angle frames the scene itself: the plot box keeps its place,
% the decorations take no room and the ticks follow the zoomed box
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
surf(peaks(30));
ax = gca();
camva(ax, 5);
drawnow();
asserts.isapprox(ax.Position, [0.13 0.11 0.775 0.815], 1e-12);
asserts.isequal(ax.TightInset, [0 0 0 0]);
asserts.isequal(ax.ZLim, [-8 10]);
asserts.isequal(ax.ZTick, -8:2:10);
asserts.isequal(ax.XTick, 0:5:30);
camva(ax, 20);
drawnow();
asserts.isequal(ax.ZTick, [-10 0 10]);
close(f);
%=============================================================================
% the same rules hold for a 2-D view: square box, no inset, fewer ticks
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
plot(1:10);
ax = gca();
camva(ax, 30);
drawnow();
asserts.isapprox(ax.PlotBoxAspectRatio, [1 1 1], 1e-12);
asserts.isequal(ax.TightInset, [0 0 0 0]);
asserts.isequal(numel(ax.XTick), 3);
asserts.isequal(numel(ax.YTick), 3);
close(f);
%=============================================================================
% the plot box aspect of a 2-D view is read from the box as drawn, between whole pixels
sizes = [560 420; 600 500; 701 333; 433 611; 800 600];
expected = [1 343/434; 1 408/465; 1 271/543; 336/498 1; 1 489/620];
for k = 1:size(sizes, 1)
  f = figure('Visible', 'off', 'Position', [100 100 sizes(k, :)]);
  plot(1:10);
  ax = gca();
  drawnow();
  asserts.isapprox(ax.PlotBoxAspectRatio(1:2), expected(k, :), 1e-12);
  close(f);
end
%=============================================================================
% a perspective view stretches to the axes box as an orthographic one does: its
% decorations take the same room, to the pixel
views = [-37.5 30; 120 60; -200 -30];
insets = [0.03688 0.04871 0.02227 0; 0.06882 0.04782 0.01165 0; 0.04539 0.02699 0.06041 0];
tickCounts = [5 4 4; 3 4 4; 5 7 4];
for k = 1:size(views, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  surf(ax, peaks(30));
  set(ax, 'Projection', 'perspective');
  view(ax, views(k, 1), views(k, 2));
  drawnow();
  asserts.isapprox(ax.Position, [0.13 0.11 0.775 0.815], 1e-12);
  counts = tickCounts(k, :);
  if (k == 2) && (abs(f.DevicePixelRatio - 1) < 1e-9)
    % an unscaled screen holds the labels of the z ruler 1.7 % closer
    counts(1) = 5;
  end
  asserts.isequal([numel(ax.ZTick), numel(ax.XTick), numel(ax.YTick)], counts);
  asserts.isapprox(ax.TightInset, insets(k, :), 0, 1.5 / 420);
  close(f);
end
%=============================================================================
% a perspective camera looking straight down keeps the rules of a 3-D view: the limits of the
% 3-D tick model, the X and Y rulers on the face nearest the camera, Y on the right
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
surf(ax, peaks);
view(ax, 2);
camproj(ax, 'perspective');
drawnow();
asserts.isequal([ax.XLim, ax.YLim, ax.ZLim], [0 50 0 50 -10 10]);
asserts.isequal(ax.ZTick, [-10 0 10]);
asserts.isapprox(ax.DataAspectRatio, [2.5 2.5 1], 1e-12);
asserts.isapprox(ax.CameraPosition, [25 25 173.2051], 1e-6);
asserts.isapprox(ax.TightInset, [0.05521 0.07143 0.05357 0.01786], 0, 3e-3);
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10);
view(ax, 2);
camproj(ax, 'perspective');
drawnow();
asserts.isequal([ax.XLim, ax.YLim, ax.ZLim], [0 10 1 10 -1 1]);
asserts.isapprox(ax.DataAspectRatio, [5 4.5 1], 1e-12);
asserts.isequal(ax.XTick, 0:2:10);
% seen orthographically from the top, the same axes stays a 2-D plot
camproj(ax, 'orthographic');
drawnow();
asserts.isequal(ax.XLim, [1 10]);
asserts.isapprox(ax.TightInset, [0.03631 0.04841 0.01339 0.01786], 0, 3e-3);
close(f);
%=============================================================================
