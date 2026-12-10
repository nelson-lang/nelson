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
% In perspective with automatic aspect ratios the view is stretched to the axes box: the
% automatic view angle frames the height of the box, whatever the width of the axes, and a
% camera moved sideways keeps it.
f = figure('Visible', 'off', 'Position', [338 144 300 517]);
moves = [0 0 0; 0.3 0 0; 0.6 0 0; 0 0.3 0; 0 0.6 0; 0 -0.6 0; 0.4 0.4 0];
angles = [10.78174 10.78174 10.78174 12.87975 16.20821 17.30336 13.99152];
for k = 1:size(moves, 1)
  clf(f);
  ax = axes(f);
  surf(ax, peaks(20));
  view(ax, -37.5, 30);
  camproj(ax, 'perspective');
  drawnow();
  camdolly(ax, moves(k, 1), moves(k, 2), moves(k, 3));
  drawnow();
  asserts.isapprox(ax.CameraViewAngle, angles(k), 1e-6);
end
f.Position = [338 144 859 517];
moves = [0 0.6 0; 0 -0.6 0; 0.6 0.6 0; 0.9 0 0; 1.5 0 0];
angles = [16.20821 17.30336 16.20821 10.78174 10.78174];
for k = 1:size(moves, 1)
  clf(f);
  ax = axes(f);
  surf(ax, peaks(20));
  view(ax, -37.5, 30);
  camproj(ax, 'perspective');
  drawnow();
  camdolly(ax, moves(k, 1), moves(k, 2), moves(k, 3));
  drawnow();
  asserts.isapprox(ax.CameraViewAngle, angles(k), 1e-6);
end
%=============================================================================
% a camera placed or aimed by hand frames the scene itself: the decorations take no room
% and the plot box keeps its place
cases = {'', [14.45 20.76 8.896 0]; 'CameraPosition', [0 0 0 0]; 'CameraTarget', [0 0 0 0]; ...
  'CameraViewAngle', [0 0 0 0]; 'CameraUpVector', [14.45 20.76 8.896 0]};
for k = 1:size(cases, 1)
  clf(f);
  ax = axes(f);
  surf(ax, peaks(20));
  view(ax, -37.5, 30);
  camproj(ax, 'perspective');
  drawnow();
  if ~isempty(cases{k, 1})
    set(ax, cases{k, 1}, get(ax, cases{k, 1}));
  end
  drawnow();
  set(ax, 'Units', 'pixels');
  asserts.isapprox(ax.Position, [112.67 57.87 665.725 421.355], 0, 0.01);
  asserts.isapprox(ax.TightInset, cases{k, 2}, 0, 0.5);
end
for move = [0.3 0.6 -0.3 -0.6]
  clf(f);
  ax = axes(f);
  surf(ax, peaks(20));
  view(ax, -37.5, 30);
  camproj(ax, 'perspective');
  drawnow();
  camdolly(ax, move, 0, 0);
  drawnow();
  set(ax, 'Units', 'pixels');
  asserts.isapprox(ax.Position, [112.67 57.87 665.725 421.355], 0, 0.01);
  asserts.isequal(ax.TightInset, [0 0 0 0]);
end
%=============================================================================
% a camera moved along its line of sight still looks at the centre of the box: its rulers
% keep their length and the limits of the box
clf(f);
ax = axes(f);
surf(ax, peaks(20));
view(ax, -37.5, 30);
camproj(ax, 'perspective');
drawnow();
camdolly(ax, 0, 0, 0.2);
drawnow();
asserts.isequal(ax.ZLim, [-8 8]);
asserts.isapprox(ax.CameraViewAngle, 13.599807, 1e-6);
close(f);
%=============================================================================
