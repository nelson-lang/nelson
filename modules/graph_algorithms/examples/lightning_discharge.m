%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% An electric discharge grows through a grid whose links have random
% resistances. The tree of shortest paths from the top spreads branch by
% branch; the branches that feed the most cells glow brightest, and the main
% bolt is the shortest path to the ground.
if ~exist('lightningFigureVisible', 'var')
  lightningFigureVisible = 'on';
end
if ~exist('lightningAnimationEnabled', 'var')
  lightningAnimationEnabled = true;
end
if ~exist('lightningRows', 'var')
  lightningRows = 90;
end
if ~exist('lightningColumns', 'var')
  lightningColumns = 120;
end
if ~exist('lightningFrameCount', 'var')
  lightningFrameCount = 70;
end
if ~exist('lightningSeed', 'var')
  lightningSeed = 5;
end
rng(lightningSeed);

[lightningSource, lightningTarget, lightningX, lightningY] = lightningGrid(lightningRows, lightningColumns);
% heavy-tailed resistances make long, forked branches; sideways links resist
% more, so the discharge heads down
lightningWeight = -log(rand(numel(lightningSource), 1)) .^ 3;
lightningSideways = (1:numel(lightningSource))' <= lightningRows * (lightningColumns - 1);
lightningWeight(lightningSideways) = 3 * lightningWeight(lightningSideways);
lightningGraph = graph(lightningSource, lightningTarget, lightningWeight);
lightningStart = (round(lightningColumns / 2) - 1) * lightningRows + 1;
[lightningTree, lightningDistance] = shortestpathtree(lightningGraph, lightningStart);

% current through a cell: the number of cells it feeds in the tree
lightningEnds = lightningTree.Edges.EndNodes;
lightningParent = zeros(numnodes(lightningTree), 1);
lightningParent(lightningEnds(:, 2)) = lightningEnds(:, 1);
[~, lightningOrder] = sort(lightningDistance, 'descend');
lightningCurrent = ones(numnodes(lightningTree), 1);
for lightningNode = reshape(lightningOrder, 1, [])
  if lightningParent(lightningNode) > 0
    lightningCurrent(lightningParent(lightningNode)) = lightningCurrent(lightningParent(lightningNode)) + lightningCurrent(lightningNode);
  end
end

% the main bolt: the shortest path to the closest cell of the bottom row
lightningGround = (0:lightningColumns - 1) * lightningRows + lightningRows;
[lightningGroundDistance, lightningClosest] = min(lightningDistance(lightningGround));
lightningBolt = shortestpath(lightningGraph, lightningStart, lightningGround(lightningClosest));

% the branches grown before the bolt reaches the ground and that carry some
% current
lightningKeep = find(lightningCurrent >= 8 & lightningDistance(:) <= lightningGroundDistance);
lightningBranches = subgraph(lightningTree, lightningKeep);
lightningBranchEnds = lightningBranches.Edges.EndNodes;
lightningBranchCurrent = lightningCurrent(lightningKeep(lightningBranchEnds(:, 2)));
lightningBranchDistance = lightningDistance(lightningKeep(lightningBranchEnds(:, 2)));
lightningIntensity = log(lightningBranchCurrent) / log(max(lightningBranchCurrent));

lightningBackground = [0.01 0.01 0.04];
lightningFigure = figure('Name', 'Lightning discharge', 'NumberTitle', 'off', 'Color', lightningBackground, ...
  'Visible', lightningFigureVisible, 'Position', [120 60 940 760]);
lightningAxes = axes('Parent', lightningFigure, 'Position', [0.02 0.06 0.96 0.88], 'Color', lightningBackground);
disableDefaultInteractivity(lightningAxes);
lightningColors = lightningGlow(lightningIntensity);
lightningPlot = plot(lightningAxes, lightningBranches, 'XData', lightningX(lightningKeep), ...
  'YData', lightningY(lightningKeep), 'NodeLabel', {}, 'Marker', 'none', 'ShowArrows', 'off', ...
  'EdgeColor', lightningColors, 'EdgeAlpha', 1, 'LineWidth', 0.5 + 3.5 * lightningIntensity .^ 2);
axis(lightningAxes, 'equal');
axis(lightningAxes, 'off');
set(lightningAxes, 'XLim', [0 lightningColumns + 1], 'YLim', [0 lightningRows + 1]);
title(lightningAxes, sprintf('Shortest-path tree of a %d x %d grid with random resistances', ...
  lightningRows, lightningColumns), 'Color', [0.85 0.90 1.00], 'FontSize', 12);
lightningInfo = text(lightningAxes, 0.5, -0.02, '', 'Units', 'normalized', 'HorizontalAlignment', 'center', ...
  'Color', [0.70 0.78 0.98], 'FontSize', 10);

lightningReach = max(lightningBranchDistance);
if lightningAnimationEnabled
  for lightningFrame = 1:lightningFrameCount
    if ~isgraphics(lightningFigure)
      break
    end
    lightningFront = lightningReach * (lightningFrame / lightningFrameCount) ^ 1.5;
    lightningShown = lightningColors;
    lightningShown(lightningBranchDistance > lightningFront, :) = repmat(lightningBackground, ...
      sum(lightningBranchDistance > lightningFront), 1);
    try
      set(lightningPlot, 'EdgeColor', lightningShown);
      set(lightningInfo, 'String', sprintf('discharge front: %.0f%%', 100 * lightningFront / lightningReach));
      drawnow();
    catch
      break
    end
  end
end
if isgraphics(lightningFigure)
  set(lightningPlot, 'EdgeColor', lightningColors);
  lightningBoltLine = line(lightningAxes, lightningX(lightningBolt), lightningY(lightningBolt), ...
    'Color', [1 1 1], 'LineWidth', 4.5);
  set(lightningInfo, 'String', sprintf(['%d cells, %d branches carry current; the main bolt crosses ', ...
    '%d cells to the ground'], numnodes(lightningGraph), numedges(lightningBranches), numel(lightningBolt)));
end
%=============================================================================
function [s, t, x, y] = lightningGrid(rows, columns)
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
function colors = lightningGlow(t)
  % from dim violet to electric blue, then white for the strongest currents
  stops = [0.18 0.08 0.40; 0.30 0.35 0.95; 0.55 0.80 1.00; 1.00 1.00 1.00];
  t = min(max(t(:), 0), 1);
  position = t * (size(stops, 1) - 1) + 1;
  k = min(floor(position), size(stops, 1) - 1);
  f = position - k;
  colors = stops(k, :) .* (1 - f) + stops(k + 1, :) .* f;
end
%=============================================================================
