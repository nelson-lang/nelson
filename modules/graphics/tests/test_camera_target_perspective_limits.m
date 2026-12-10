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
% In perspective a target set off the centre of the box widens the automatic view angle:
% the rulers shrink by as much, and a shorter z ruler takes other limits.
set(groot, 'DefaultFigurePosition', [338 144 859 517]);
f = figure('Visible', 'off');
offsets = [2 0 0; 0 3 0; 0 0 3; 4 4 0; -5 0 2; 0 -4 -3; 3 3 3; 5 0 0];
expectedZLim = [-8 8; -8 8; -6.3605 10; -6.3605 10; -8 8; -6.3605 10; -6.3605 10; -8 8];
expectedAngle = [11.19546; 11.55841; 11.61185; 11.34773; 11.23489; 14.34558; 12.96610; 11.82721];
for k = 1:size(offsets, 1)
  clf(f);
  ax = axes(f);
  surf(ax, peaks(20));
  view(ax, -37.5, 30);
  camproj(ax, 'perspective');
  drawnow();
  ax.CameraTarget = [10 10 0] + offsets(k, :);
  drawnow();
  asserts.isapprox(ax.ZLim, expectedZLim(k, :), 1e-4);
  asserts.isapprox(ax.CameraViewAngle, expectedAngle(k), 1e-4);
  asserts.isequal(ax.CameraViewAngleMode, 'auto');
end
%=============================================================================
% an orthographic view keeps its limits
for k = 1:size(offsets, 1)
  clf(f);
  ax = axes(f);
  surf(ax, peaks(20));
  view(ax, -37.5, 30);
  drawnow();
  ax.CameraTarget = [10 10 0] + offsets(k, :);
  drawnow();
  asserts.isequal(ax.ZLim, [-8 8]);
end
%=============================================================================
% the rulers a view angle zooms keep their ticks a line height apart, counted again for the
% limits chosen: the ticks are the ones of the same limits set by hand
offsets = [0 3 0; 0 0 3; -5 0 2; 0 -4 -3; 3 3 3; 0 0 -3; 0 0 5; 2 2 2];
expectedTicks = {-8:2:8, -6:2:10, -8:2:8, -5:5:10, -5:5:10, -5:5:10, -5:5:10, -5:5:10};
for k = 1:size(offsets, 1)
  clf(f);
  ax = axes(f);
  surf(ax, peaks(20));
  view(ax, -37.5, 30);
  camproj(ax, 'perspective');
  drawnow();
  ax.CameraTarget = [10 10 0] + offsets(k, :);
  drawnow();
  asserts.isapprox(ax.ZTick, expectedTicks{k}, 1e-10);
  limits = ax.ZLim;
  ax.ZLim = limits;
  drawnow();
  asserts.isapprox(ax.ZTick, expectedTicks{k}, 1e-10);
end
%=============================================================================
% a manual view angle: finer ticks up to the same angle as the reference, in both projections
cases = {'orthographic', [-8 8], 12.72, 9, 12.80, 3; ...
  'orthographic', [-6.3605 10], 11.14, 9, 11.24, 4; ...
  'perspective', [-8 8], 13.34, 9, 13.42, 3; ...
  'perspective', [-6.3605 10], 11.68, 9, 11.78, 4};
for k = 1:size(cases, 1)
  for j = [3 5]
    clf(f);
    ax = axes(f);
    surf(ax, peaks(20));
    view(ax, -37.5, 30);
    camproj(ax, cases{k, 1});
    ax.ZLim = cases{k, 2};
    drawnow();
    ax.CameraViewAngle = cases{k, j};
    drawnow();
    asserts.isequal(numel(ax.ZTick), cases{k, j + 1});
  end
end
close(f);
%=============================================================================
