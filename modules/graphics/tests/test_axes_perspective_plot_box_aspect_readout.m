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
% In perspective, a 3D box stretched to fill its axes reports the PlotBoxAspectRatio of the
% orthographic rule measured on the unit cube as the camera shows it: the plot box width and
% height grow by how much wider and taller the camera sees the cube than an orthographic view
% does. The automatic camera stands ten half diagonals of the cube away; a camera placed by
% hand counts from where it stands. Only the readout changes: the camera does not move.
% Measured values.
%=============================================================================
% {view, orthographic PlotBoxAspectRatio, perspective PlotBoxAspectRatio, perspective view angle}
views = { ...
  [0 20], [1 0.79032 0.79032], [1 0.73271 0.73271], 8.76567; ...
  [2 20], [1 0.79079 0.79050], [1 0.75901 0.75867], 8.86257; ...
  [90 20], [0.79032 1 0.79032], [0.73271 1 0.73271], 8.76567; ...
  [0 60], [1 0.79032 0.79032], [1 0.72832 0.72832], 9.21276; ...
  [0 89], [1 0.79032 0.79032], [1 0.77592 0.77592], 7.12590; ...
  [30 20], [1 0.89043 0.83024], [1 0.88305 0.81834], 9.81900; ...
  [-37.5 30], [1 0.94188 0.85179], [1 0.93553 0.83460], 10.78174};
for k = 1:size(views, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes('Parent', f);
  surf(ax, peaks(20));
  view(ax, views{k, 1});
  drawnow();
  asserts.isapprox(ax.PlotBoxAspectRatio, views{k, 2}, 0, 1e-5);
  position = ax.CameraPosition;
  set(ax, 'Projection', 'perspective');
  drawnow();
  asserts.isapprox(ax.PlotBoxAspectRatio, views{k, 3}, 0, 1e-5);
  asserts.isequal(ax.PlotBoxAspectRatioMode, 'auto');
  asserts.isapprox(ax.CameraPosition, position, 1e-12);
  asserts.isapprox(ax.CameraViewAngle, views{k, 4}, 0, 1e-5);
  camproj(ax, 'orthographic');
  drawnow();
  asserts.isapprox(ax.PlotBoxAspectRatio, views{k, 2}, 0, 1e-5);
  close(f);
end
%=============================================================================
% a front view shows the cube's faces as they are: perspective reads as orthographic
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
surf(ax, peaks(20));
view(ax, 0, 0);
camproj(ax, 'perspective');
drawnow();
asserts.isapprox(ax.PlotBoxAspectRatio, [1 0.79032 0.79032], 0, 1e-5);
close(f);
%=============================================================================
% the readout does not depend on the data
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
plot3(ax, [0 10], [0 1], [0 100]);
set(ax, 'Projection', 'perspective', 'View', [-37.5 30]);
drawnow();
asserts.isapprox(ax.PlotBoxAspectRatio, [1 0.93553 0.83460], 0, 1e-5);
close(f);
%=============================================================================
% a camera placed by hand: {camera setting, perspective PlotBoxAspectRatio}
cameras = { ...
  @(ax) campos(ax, [-20 -40 30]), [1 0.86896 0.78571]; ...
  @(ax) campos(ax, [-200 -400 300]), [1 0.86778 0.81561]; ...
  @(ax) campos(ax, [10 -60 30]), [1 0.65735 0.65735]; ...
  @(ax) camtarget(ax, [5 5 0]), [1 0.92872 0.82333]; ...
  @(ax) camroll(ax, 30), [0.94655 1 0.92373]; ...
  @(ax) camup(ax, [1 0 1]), [0.94637 1 0.92483]};
for k = 1:size(cameras, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes('Parent', f);
  surf(ax, peaks(20));
  set(ax, 'Projection', 'perspective');
  cameras{k, 1}(ax);
  drawnow();
  asserts.isapprox(ax.PlotBoxAspectRatio, cameras{k, 2}, 0, 1e-5);
  close(f);
end
%=============================================================================
% a given aspect, read with its smallest side set to 1, and a view angle set by hand keep
% their box in perspective
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
surf(ax, peaks(20));
set(ax, 'Projection', 'perspective', 'View', [0 20], 'PlotBoxAspectRatio', [1 1 0.5]);
drawnow();
asserts.isequal(ax.PlotBoxAspectRatio, [2 2 1]);
set(ax, 'PlotBoxAspectRatioMode', 'auto', 'CameraViewAngle', 9);
drawnow();
asserts.isequal(ax.PlotBoxAspectRatio, [1 1 1]);
close(f);
%=============================================================================
