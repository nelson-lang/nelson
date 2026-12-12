%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% A social network with hidden communities starts as a random cloud. The
% force-directed layout pulls each community together, node sizes follow
% PageRank, and the bridges with the highest betweenness light up.
if ~exist('networkFigureVisible', 'var')
  networkFigureVisible = 'on';
end
if ~exist('networkAnimationEnabled', 'var')
  networkAnimationEnabled = true;
end
if ~exist('networkFrameCount', 'var')
  networkFrameCount = 60;
end
if ~exist('networkCommunityCount', 'var')
  networkCommunityCount = 6;
end
if ~exist('networkCommunitySize', 'var')
  networkCommunitySize = 30;
end
if ~exist('networkSeed', 'var')
  networkSeed = 11;
end
rng(networkSeed);

% planted communities: dense inside, a few links between them
networkNodeCount = networkCommunityCount * networkCommunitySize;
networkGroup = repelem(1:networkCommunityCount, networkCommunitySize)';
[networkI, networkJ] = find(triu(true(networkNodeCount), 1));
networkSame = networkGroup(networkI) == networkGroup(networkJ);
networkKeep = (networkSame & rand(size(networkI)) < 0.16) | (~networkSame & rand(size(networkI)) < 0.004);
networkGraph = graph(networkI(networkKeep), networkJ(networkKeep), [], networkNodeCount);
% keep the largest connected component
[networkBins, networkBinSizes] = conncomp(networkGraph);
[~, networkLargest] = max(networkBinSizes);
networkKept = find(networkBins == networkLargest);
networkGraph = subgraph(networkGraph, networkKept);
networkGroup = networkGroup(networkKept);

networkRank = centrality(networkGraph, 'pagerank');
networkBetweenness = centrality(networkGraph, 'betweenness');
networkEnds = networkGraph.Edges.EndNodes;
networkBridge = networkGroup(networkEnds(:, 1)) ~= networkGroup(networkEnds(:, 2));

networkPalette = [0.98 0.36 0.42; 0.99 0.72 0.25; 0.40 0.86 0.50; 0.25 0.78 0.98; 0.62 0.48 0.98; 0.98 0.50 0.85];
networkNodeColors = networkPalette(mod(networkGroup - 1, size(networkPalette, 1)) + 1, :);
networkEdgeColors = networkNodeColors(networkEnds(:, 1), :) * 0.75;
networkEdgeColors(networkBridge, :) = repmat([0.55 0.58 0.66], sum(networkBridge), 1);
networkSizes = 3 + 14 * sqrt((networkRank - min(networkRank)) / max(max(networkRank) - min(networkRank), eps));

networkBackground = [0.02 0.03 0.06];
networkFigure = figure('Name', 'Network communities', 'NumberTitle', 'off', 'Color', networkBackground, ...
  'Visible', networkFigureVisible, 'Position', [120 60 900 860]);
networkAxes = axes('Parent', networkFigure, 'Position', [0.03 0.07 0.94 0.85], 'Color', networkBackground);
disableDefaultInteractivity(networkAxes);
networkX = rand(1, numnodes(networkGraph)) * 2 - 1;
networkY = rand(1, numnodes(networkGraph)) * 2 - 1;
networkPlot = plot(networkAxes, networkGraph, 'XData', networkX, 'YData', networkY, 'NodeLabel', {}, ...
  'NodeColor', networkNodeColors, 'MarkerSize', networkSizes, 'EdgeColor', networkEdgeColors, ...
  'EdgeAlpha', 0.45, 'LineWidth', 0.6);
axis(networkAxes, 'equal');
axis(networkAxes, 'off');
title(networkAxes, sprintf('%d people, %d friendships, %d hidden communities', numnodes(networkGraph), ...
  numedges(networkGraph), networkCommunityCount), 'Color', [0.90 0.93 0.98], 'FontSize', 12);
networkInfo = text(networkAxes, 0.5, -0.02, '', 'Units', 'normalized', 'HorizontalAlignment', 'center', ...
  'Color', [0.70 0.80 0.95], 'FontSize', 10);

if networkAnimationEnabled
  for networkFrame = 1:networkFrameCount
    if ~isgraphics(networkFigure)
      break
    end
    try
      layout(networkPlot, 'force', 'Iterations', 4, 'XStart', get(networkPlot, 'XData'), ...
        'YStart', get(networkPlot, 'YData'), 'UseGravity', true);
      set(networkInfo, 'String', sprintf('force-directed layout: step %d of %d', networkFrame, networkFrameCount));
      networkFitView(networkAxes, networkPlot);
      drawnow();
    catch
      break
    end
  end
end
if isgraphics(networkFigure)
  % the five strongest bridges: highest betweenness among the edges between communities
  networkEdgeBetweenness = networkBetweenness(networkEnds(:, 1)) + networkBetweenness(networkEnds(:, 2));
  networkEdgeBetweenness(~networkBridge) = -Inf;
  [~, networkOrder] = sort(networkEdgeBetweenness, 'descend');
  networkTopBridges = networkOrder(1:min(5, sum(networkBridge)));
  networkFitView(networkAxes, networkPlot);
  % drawn over the translucent edges so that they stand out
  networkXData = get(networkPlot, 'XData');
  networkYData = get(networkPlot, 'YData');
  networkBridgeEnds = networkEnds(networkTopBridges, :);
  networkBridgeLines = line(networkAxes, networkXData(networkBridgeEnds)', networkYData(networkBridgeEnds)', ...
    'Color', [1 1 1], 'LineWidth', 3);
  [~, networkHub] = max(networkRank);
  highlight(networkPlot, networkHub, 'NodeColor', [1 1 1], 'MarkerSize', networkSizes(networkHub) + 4);
  set(networkInfo, 'String', sprintf(['node size: PageRank (white: the hub, node %d); white lines: the 5 bridges ', ...
    'with the highest betweenness'], networkHub));
end
%=============================================================================
function networkFitView(ax, h)
  x = get(h, 'XData');
  y = get(h, 'YData');
  margin = 0.06 * max([max(x) - min(x), max(y) - min(y), eps]);
  set(ax, 'XLim', [min(x) - margin, max(x) + margin], 'YLim', [min(y) - margin, max(y) + margin]);
end
%=============================================================================
