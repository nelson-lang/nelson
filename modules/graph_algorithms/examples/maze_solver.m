%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% A perfect maze is the minimum spanning tree of a grid with random weights.
% A breadth-first wave floods it from the entrance, then the shortest path to
% the exit lights up.
if ~exist('mazeFigureVisible', 'var')
  mazeFigureVisible = 'on';
end
if ~exist('mazeAnimationEnabled', 'var')
  mazeAnimationEnabled = true;
end
if ~exist('mazeRows', 'var')
  mazeRows = 32;
end
if ~exist('mazeColumns', 'var')
  mazeColumns = 48;
end
if ~exist('mazeFrameCount', 'var')
  mazeFrameCount = 90;
end
if ~exist('mazeSeed', 'var')
  mazeSeed = 7;
end
rng(mazeSeed);

% grid graph: node (r, c) has index (c - 1) * rows + r
[mazeGridSource, mazeGridTarget, mazeX, mazeY] = mazeGridEdges(mazeRows, mazeColumns);
mazeGrid = graph(mazeGridSource, mazeGridTarget, rand(numel(mazeGridSource), 1));
mazeTree = minspantree(mazeGrid);

mazeStart = 1;
mazeGoal = mazeRows * mazeColumns;
mazeDistance = distances(mazeTree, mazeStart, 'Method', 'unweighted');
[mazePath, ~, mazePathEdges] = shortestpath(mazeTree, mazeStart, mazeGoal);
mazeEnds = mazeTree.Edges.EndNodes;
mazeEdgeDistance = max(mazeDistance(mazeEnds(:, 1)), mazeDistance(mazeEnds(:, 2)))';

mazeBackground = [0.03 0.04 0.07];
mazeWall = [0.16 0.19 0.27];
mazeFigure = figure('Name', 'Maze solver', 'NumberTitle', 'off', 'Color', mazeBackground, ...
  'Visible', mazeFigureVisible, 'Position', [120 80 980 700]);
mazeAxes = axes('Parent', mazeFigure, 'Position', [0.03 0.07 0.94 0.86], 'Color', mazeBackground);
disableDefaultInteractivity(mazeAxes);
mazePlot = plot(mazeAxes, mazeTree, 'XData', mazeX, 'YData', mazeY, 'NodeLabel', {}, ...
  'Marker', 'none', 'EdgeColor', mazeWall, 'EdgeAlpha', 1, 'LineWidth', 5);
axis(mazeAxes, 'equal');
axis(mazeAxes, 'off');
set(mazeAxes, 'XLim', [0 mazeColumns + 1], 'YLim', [0 mazeRows + 1]);
title(mazeAxes, sprintf('%d x %d maze: minimum spanning tree, breadth-first wave, shortest path', ...
  mazeRows, mazeColumns), 'Color', [0.90 0.93 0.98], 'FontSize', 12);
mazeInfo = text(mazeAxes, 0.5, -0.02, '', 'Units', 'normalized', 'HorizontalAlignment', 'center', ...
  'Color', [0.70 0.80 0.95], 'FontSize', 10);

mazeFarthest = max(mazeDistance);
mazeColors = mazeWaveColors(mazeEdgeDistance / mazeFarthest);
if mazeAnimationEnabled
  for mazeFrame = 1:mazeFrameCount
    if ~isgraphics(mazeFigure)
      break
    end
    mazeFront = mazeFarthest * mazeFrame / mazeFrameCount;
    mazeEdgeColors = repmat(mazeWall, numedges(mazeTree), 1);
    mazeReached = mazeEdgeDistance <= mazeFront;
    mazeEdgeColors(mazeReached, :) = mazeColors(mazeReached, :);
    % the edges at the front glow
    mazeGlow = mazeReached & mazeEdgeDistance > mazeFront - 2;
    mazeEdgeColors(mazeGlow, :) = repmat([1 1 1], sum(mazeGlow), 1);
    try
      set(mazePlot, 'EdgeColor', mazeEdgeColors);
      set(mazeInfo, 'String', sprintf('breadth-first wave: %d of %d steps', round(mazeFront), mazeFarthest));
      drawnow();
    catch
      break
    end
  end
end
if isgraphics(mazeFigure)
  set(mazePlot, 'EdgeColor', mazeColors);
  highlight(mazePlot, 'Edges', mazePathEdges, 'EdgeColor', [1.00 0.84 0.20], 'LineWidth', 7);
  highlight(mazePlot, [mazeStart, mazeGoal], 'Marker', 'o', 'NodeColor', [1.00 0.84 0.20], 'MarkerSize', 12);
  set(mazeInfo, 'String', sprintf('%d cells, %d corridors, the exit is %d steps away (the farthest cell: %d)', ...
    numnodes(mazeTree), numedges(mazeTree), numel(mazePath) - 1, mazeFarthest));
end
%=============================================================================
function [s, t, x, y] = mazeGridEdges(rows, columns)
  index = reshape(1:rows * columns, rows, columns);
  right = [reshape(index(:, 1:end - 1), [], 1), reshape(index(:, 2:end), [], 1)];
  down = [reshape(index(1:end - 1, :), [], 1), reshape(index(2:end, :), [], 1)];
  s = [right(:, 1); down(:, 1)];
  t = [right(:, 2); down(:, 2)];
  [r, c] = ndgrid(1:rows, 1:columns);
  x = c(:)';
  y = rows + 1 - r(:)';
end
%=============================================================================
function colors = mazeWaveColors(t)
  % from deep blue through cyan and green to magenta, along the wave
  stops = [0.10 0.25 0.85; 0.00 0.80 0.95; 0.20 0.90 0.45; 0.95 0.30 0.75];
  t = min(max(t(:), 0), 1);
  position = t * (size(stops, 1) - 1) + 1;
  k = min(floor(position), size(stops, 1) - 1);
  f = position - k;
  colors = stops(k, :) .* (1 - f) + stops(k + 1, :) .* f;
end
%=============================================================================
