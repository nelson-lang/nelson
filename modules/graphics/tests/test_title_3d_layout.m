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
% The title of a 3D view sits where a 2D one does, above the Position box.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax2 = axes('Parent', f);
plot(ax2, 1:10);
t2 = title(ax2, 'T');
drawnow();
set(ax2, 'Units', 'pixels');
top2D = ax2.TightInset(4);
close(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
surf(ax, peaks(10));
t = title(ax, 'T');
drawnow();
%=============================================================================
% its data Position lies in the plane of the camera target, facing the view
views = [-37.5 30; 45 20; 30 60; 120 10; 10 80];
for k = 1:size(views, 1)
  view(ax, views(k, :));
  drawnow();
  aspect = ax.DataAspectRatio;
  direction = (ax.CameraPosition - ax.CameraTarget) ./ aspect;
  direction = direction / norm(direction);
  depth = dot((t.Position - ax.CameraTarget) ./ aspect, direction);
  asserts.isapprox(depth, 0, 0, 1e-9);
end
%=============================================================================
view(ax, -37.5, 30);
drawnow();
set(ax, 'Units', 'pixels');
asserts.isapprox(ax.TightInset(4), 19.6667, 0, 0.5);
asserts.isapprox(ax.TightInset(4), top2D, 0, 1e-9);
%=============================================================================
% in pixels, above the box between whole pixels, whatever the camera
set(t, 'Units', 'pixels');
asserts.isequal(t.PositionMode, 'auto');
pixels3D = t.Position;
asserts.isapprox(pixels3D, [218 346.75 0], 0, 0.25);
extent = t.Extent;
asserts.isapprox(extent(2), t.Position(2), 0, 1e-9);
view(ax, 30, 60);
drawnow();
asserts.isapprox(t.Position, pixels3D, 0, 1e-9);
set(t, 'Units', 'normalized');
asserts.isapprox(t.Position(1), 0.5, 0, 1e-3);
asserts.istrue(t.Position(2) > 1);
%=============================================================================
% a Position given by the user is kept
set(t, 'Units', 'pixels', 'Position', [100 300 0]);
drawnow();
asserts.isequal(t.PositionMode, 'manual');
asserts.isequal(t.Position, [100 300 0]);
extent = t.Extent;
asserts.isapprox(extent(2), 300, 0, 1e-9);
close(f);
%=============================================================================
% a 2D view of 3D data keeps its title at the middle of the z limits
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
plot3(ax, [0 1], [0 1], [0 1]);
view(ax, 2);
t = title(ax, 'T');
drawnow();
asserts.isapprox(t.Position, [0.5 1.00802 0.5], 0, 1e-4);
close(f);
%=============================================================================
