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
% A view from straight above is 2-D only at an azimuth of 0 with an automatic up vector:
% turned by its azimuth or by an up vector set by hand, it is a 3-D view whose box turns
% on the screen.
set(groot, 'DefaultFigurePosition', [338 144 859 517]);
f = figure('Visible', 'off');
ax = axes('Parent', f);
surf(ax, peaks(30));
view(ax, 0, 90);
drawnow();
asserts.isapprox(ax.ZLim, [-6.43 8.021], 1e-3);
asserts.isapprox(ax.CameraTarget, [15 15 0.7954], 1e-3);
asserts.isequal(ax.CameraUpVector, [0 1 0]);
%=============================================================================
% turned by 30 degrees: the up vector follows the azimuth in data units, the limits and
% aspect ratios are those of a 3-D view
view(ax, 30, 90);
drawnow();
asserts.isapprox(ax.CameraUpVector, [-15 15 * sqrt(3) 0], 1e-12);
asserts.isequal(ax.ZLim, [-10 10]);
asserts.isapprox(ax.CameraTarget, [15 15 0], 1e-12, 1e-12);
asserts.isapprox(ax.CameraViewAngle, 9.0189, 1e-4);
asserts.isapprox(ax.DataAspectRatio, [1.5 1.5 1], 1e-12);
asserts.isapprox(ax.PlotBoxAspectRatio, [1 0.8047 0.6866], 1e-4);
set(ax, 'Units', 'pixels');
asserts.isapprox(ax.TightInset, [19.16 27.23 30.55 0], 0, 0.05);
set(ax, 'Units', 'normalized');
%=============================================================================
% a quarter turn: a unit up vector, the rulers on the left and at the bottom with their
% ticks inside the box
quarterTurns = [90 -1 0; 180 0 -1; -90 1 0];
expectedInsets = [20.33 20.33 7.5 7.5; 20.33 20.33 4 7.5; 20.33 20.33 4 7.5];
for k = 1:size(quarterTurns, 1)
  view(ax, quarterTurns(k, 1), 90);
  drawnow();
  asserts.isequal(ax.CameraUpVector, [quarterTurns(k, 2:3) 0]);
  asserts.isequal(ax.ZLim, [-10 10]);
  set(ax, 'Units', 'pixels');
  asserts.isapprox(ax.TightInset, expectedInsets(k, :), 0, 0.05);
  set(ax, 'Units', 'normalized');
end
view(ax, 90, 90);
drawnow();
asserts.isapprox(ax.PlotBoxAspectRatio, [0.6331 1 0.6331], 1e-4);
%=============================================================================
% the whole degrees of the azimuth choose a quarter turn
view(ax, 0.5, 90);
drawnow();
asserts.isequal(ax.CameraUpVector, [0 1 0]);
asserts.isequal(ax.ZLim, [-10 10]);
set(ax, 'Units', 'pixels');
asserts.isapprox(ax.TightInset, [20.33 20.33 7.5 7.5], 0, 0.05);
set(ax, 'Units', 'normalized');
view(ax, 1, 90);
drawnow();
asserts.isapprox(ax.CameraUpVector, [-30 * sind(1) 30 * cosd(1) 0], 1e-12);
% past a sideways quarter turn the up vector stays on the axis, and a ruler goes to the
% other side: the y ruler to the top at 90.5, the x ruler to the right at -90.5
pastTurns = [90.1 -1 0; 90.5 -1 0; 90.9 -1 0; -90.5 1 0; 269.5 1 0];
expectedInsets = [20.33 7.5 7.5 20.33; 20.33 7.5 7.5 20.33; 20.33 7.5 7.5 20.33; ...
  7.5 20.33 20.33 7.5; 7.5 20.33 20.33 7.5];
for k = 1:size(pastTurns, 1)
  view(ax, pastTurns(k, 1), 90);
  drawnow();
  asserts.isequal(ax.CameraUpVector, [pastTurns(k, 2:3) 0]);
  set(ax, 'Units', 'pixels');
  asserts.isapprox(ax.TightInset, expectedInsets(k, :), 0, 0.05);
  set(ax, 'Units', 'normalized');
end
%=============================================================================
% the labels of a turned top view lie along their rulers and face them, as on a 2-D axes
labelCases = {90, 90, [-23.333 211.5], 90, 'bottom', [333.5 -20.667], 0, 'top'; ...
  90.5, 90, [-23.333 211.5], 90, 'bottom', [333.5 443.67], 0, 'bottom'; ...
  -90.5, 90, [690.33 211.5], 90, 'top', [333.5 -20.667], 0, 'top'; ...
  0.5, 90, [333.5 -20.667], 0, 'top', [-23.333 211.5], 90, 'bottom'; ...
  180, 90, [333.5 -20.667], 0, 'top', [-23.333 211.5], 90, 'bottom'; ...
  90.5, -90, [-23.333 211.5], 90, 'bottom', [333.5 -20.667], 0, 'top'; ...
  -90.5, -90, [690.33 211.5], 90, 'top', [333.5 443.67], 0, 'bottom'; ...
  0.5, -90, [333.5 443.67], 0, 'bottom', [-23.333 211.5], 90, 'bottom'};
hx = xlabel(ax, 'x');
hy = ylabel(ax, 'y');
for k = 1:size(labelCases, 1)
  view(ax, labelCases{k, 1}, labelCases{k, 2});
  drawnow();
  set([hx hy], 'Units', 'pixels');
  asserts.isapprox(hx.Position(1:2), labelCases{k, 3}, 0, 0.05);
  asserts.isequal(hx.Rotation, labelCases{k, 4});
  asserts.isequal(hx.HorizontalAlignment, 'center');
  asserts.isequal(hx.VerticalAlignment, labelCases{k, 5});
  asserts.isapprox(hy.Position(1:2), labelCases{k, 6}, 0, 0.05);
  asserts.isequal(hy.Rotation, labelCases{k, 7});
  asserts.isequal(hy.HorizontalAlignment, 'center');
  asserts.isequal(hy.VerticalAlignment, labelCases{k, 8});
  set([hx hy], 'Units', 'data');
end
% in perspective, the level ruler stays at the bottom and the upright one goes to the
% right, its label facing it
camproj(ax, 'perspective');
perspectiveCases = [0 90; 90 90; 90.5 90; 180 90; -90 90];
for k = 1:size(perspectiveCases, 1)
  view(ax, perspectiveCases(k, 1), perspectiveCases(k, 2));
  drawnow();
  set([hx hy ax], 'Units', 'pixels');
  inset = ax.TightInset;
  asserts.isapprox(inset(2:4), [46.81 54.64 7.5], 0, 0.05);
  xUpright = mod(perspectiveCases(k, 1), 180) ~= 0;
  upright = hy;
  level = hx;
  if xUpright
    upright = hx;
    level = hy;
  end
  asserts.isapprox(upright.Position(1:2), [704.64 211.5], 0, 0.05);
  asserts.isequal(upright.Rotation, 90);
  asserts.isequal(upright.VerticalAlignment, 'top');
  asserts.isapprox(level.Position(2), -29.81, 0, 0.05);
  asserts.isequal(level.Rotation, 0);
  asserts.isequal(level.HorizontalAlignment, 'right');
  set([hx hy ax], 'Units', 'normalized');
  set([hx hy], 'Units', 'data');
end
view(ax, -90.5, 90);
drawnow();
set(hx, 'Units', 'pixels');
asserts.isapprox(hx.Position(1:2), [-37.643 211.5], 0, 0.05);
asserts.isequal(hx.VerticalAlignment, 'bottom');
set(hx, 'Units', 'data');
% seen from below, the rulers lie on the far face: an upright label keeps its distance from
% the side of the box as drawn, and a ruler past a quarter turn moves the z ruler to the top
% left corner, its tick labels above the box
belowCases = {0, -90, hy, [706.46 211.5], [41.96 25.65 56.46 0]; ...
  90, -90, hx, [706.46 211.5], [41.96 25.65 56.46 0]; ...
  0.5, -90, hy, [-39.458 211.5], [56.46 25.65 0 36.96]; ...
  90.5, -90, hx, [-39.458 211.5], [56.46 25.65 0 36.96]; ...
  89.5, 90, hx, [-37.515 209.47], [54.52 45.77 7.776 31.37]};
for k = 1:size(belowCases, 1)
  view(ax, belowCases{k, 1}, belowCases{k, 2});
  drawnow();
  upright = belowCases{k, 3};
  set([upright ax], 'Units', 'pixels');
  asserts.isapprox(upright.Position(1:2), belowCases{k, 4}, 0, 0.05);
  asserts.isequal(upright.Rotation, 90);
  asserts.isapprox(ax.TightInset, belowCases{k, 5}, 0, 0.05);
  set(ax, 'Units', 'normalized');
  set(upright, 'Units', 'data');
end
camproj(ax, 'orthographic');
delete([hx hy]);
%=============================================================================
% an up vector set by hand keeps the 3-D limits
view(ax, 0, 90);
ax.CameraUpVector = [1 1 0];
drawnow();
asserts.isequal(ax.ZLim, [-10 10]);
asserts.isapprox(ax.CameraViewAngle, 9.3357, 1e-4);
close(f);
%=============================================================================
% camorbit up to the top keeps the 3-D limits and target
f = figure('Visible', 'off');
ax = axes('Parent', f);
surf(ax, peaks(30));
drawnow();
camorbit(ax, 10, 60);
drawnow();
asserts.isequal(ax.View(2), 90);
asserts.isequal(ax.ZLim, [-10 10]);
asserts.isapprox(ax.CameraTarget, [15 15 0], 1e-12, 1e-12);
asserts.isapprox(ax.CameraViewAngle, 8.9053, 1e-4);
close(f);
%=============================================================================
% from below, turned by 30 degrees
f = figure('Visible', 'off');
ax = axes('Parent', f);
plot3(ax, [0 60], [0 30], [0 5]);
view(ax, 30, -90);
drawnow();
asserts.isapprox(ax.CameraUpVector, [30 -15 * sqrt(3) 0], 1e-12);
%=============================================================================
% the Z ruler of a 2-D view is not drawn: its limits stay on the data and its ticks are
% those of a ruler of no length
view(ax, 2);
drawnow();
asserts.isequal(ax.ZLim, [0 5]);
asserts.isequal(ax.ZTick, [0 5]);
cla(ax);
plot3(ax, 1:10, (1:10) .^ 2, 1:10);
view(ax, 0, 90);
drawnow();
asserts.isequal(ax.ZLim, [1 10]);
asserts.isequal(ax.ZTick, [5 10]);
close(f);
%=============================================================================
