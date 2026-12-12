%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function bubblecloudDraw(h, ax)
  % Draws the bubbles, labels and legend of the bubble cloud chart h into its axes
  % ax from the chart properties; ax.UserData.GroupLevels keeps the group order.
  sizes = double(h.SizeData(:));
  labels = cellColumn(h.LabelData, numel(sizes));
  groups = cellColumn(h.GroupData, numel(sizes));
  groupLevels = {''};
  if isstruct(ax.UserData) && isfield(ax.UserData, 'GroupLevels')
    groupLevels = ax.UserData.GroupLevels;
  end
  [sizes, labels, groups] = largestBubbles(sizes, labels, groups, h.MaxDisplayBubbles);
  present = false(size(groupLevels));
  for k = 1:numel(groupLevels)
    present(k) = any(strcmp(groups, groupLevels{k}));
  end
  if any(present)
    groupLevels = groupLevels(present);
  end
  opts = struct('FaceColor', h.FaceColor, 'EdgeColor', h.EdgeColor, ...
    'FaceAlpha', double(h.FaceAlpha), 'ColorOrder', h.ColorOrder, ...
    'FontColor', h.FontColor, 'FontName', h.FontName, 'FontSize', double(h.FontSize), ...
    'LegendTitle', h.LegendTitle);
  [x, y, radii, bubbleHandles] = drawBubbleCloud(ax, sizes, labels, groups, groupLevels, opts);
  axis(ax, 'equal');
  updateBubbleCloudAxes(ax, x, y, radii, h.Position);
  if strcmp(char(h.LegendVisible), 'on')
    updateBubbleCloudLegend(ax, bubbleHandles, groups, groupLevels, opts);
  end
  fitBubbleCloudLimits(ax, x, y, radii);
end
%=============================================================================
function values = cellColumn(values, n)
  % the labels or groups as a column of text, '' when there are none
  if isempty(values) || numel(values) ~= n
    values = repmat({''}, n, 1);
  else
    values = graphicsLabelsFromValue(values, n);
  end
end
%=============================================================================
function [sizes, labels, groups] = largestBubbles(sizes, labels, groups, maxCount)
  % the maxCount largest bubbles, in their order
  n = numel(sizes);
  maxCount = floor(double(maxCount));
  if maxCount >= n
    return
  end
  [~, order] = sort(abs(sizes), 'descend');
  keep = sort(order(1:max(maxCount, 0)));
  sizes = sizes(keep);
  labels = labels(keep);
  groups = groups(keep);
end
%=============================================================================
function [x, y, radii, bubbleHandles] = drawBubbleCloud(parent, sizes, labels, groups, groupLevels, opts)
  n = numel(sizes);
  radii = bubbleRadii(sizes);
  [x, y] = cloudPositions(radii, groups, groupLevels);
  colors = groupColors(opts.ColorOrder, groups, groupLevels, opts.FaceColor);
  % 'flat' edges take the ColorOrder color of their group, whatever FaceColor is
  edgeColors = groupColors(opts.ColorOrder, groups, groupLevels, 'flat');
  bubbleHandles = [];
  for k = 1:n
    displayName = legendDisplayName(groups, k);
    [circleX, circleY] = circleData(x(k), y(k), radii(k));
    edgeColor = opts.EdgeColor;
    if ischar(edgeColor) && strcmp(edgeColor, 'flat')
      edgeColor = edgeColors(k, :);
    end
    bubbleHandles = [bubbleHandles, patch('Parent', parent, 'XData', circleX, 'YData', circleY, ...
      'FaceColor', colors(k, :), 'FaceAlpha', opts.FaceAlpha, 'EdgeColor', edgeColor, ...
      'LineWidth', 1, 'DisplayName', displayName)];
    text(x(k), y(k), labels{k}, 'Parent', parent, 'HorizontalAlignment', 'center', ...
      'VerticalAlignment', 'middle', 'Color', opts.FontColor, 'FontName', opts.FontName, ...
      'FontSize', opts.FontSize);
  end
end
%=============================================================================
function [x, y] = circleData(cx, cy, radius)
  % 180 segments keep a large bubble round on screen
  theta = (0:180) * 2 * pi / 180;
  x = cx + radius * cos(theta);
  y = cy + radius * sin(theta);
end
%=============================================================================
function radii = bubbleRadii(sizes)
  sizes = abs(sizes(:));
  if all(sizes == 0)
    radii = ones(size(sizes));
  else
    radii = sqrt(sizes) ./ max(sqrt(sizes));
  end
end
%=============================================================================
function [x, y] = cloudPositions(radii, groups, groupLevels)
  if nargin >= 3 && isGroupedBubbleCloud(groupLevels)
    [x, y] = groupedCloudPositions(radii, groups, groupLevels);
    return
  end
  % the largest bubble on the left, the next on its right, the others packed around
  [x, y] = compactCloudPositions(radii);
end
%=============================================================================
function tf = isGroupedBubbleCloud(groupLevels)
  tf = numel(groupLevels) > 1 || (numel(groupLevels) == 1 && ~isempty(groupLevels{1}));
end
%=============================================================================
function [x, y] = groupedCloudPositions(radii, groups, groupLevels)
  x = zeros(numel(radii), 1);
  y = zeros(numel(radii), 1);
  groupRadii = zeros(numel(groupLevels), 1);
  for k = 1:numel(groupLevels)
    indices = find(strcmp(groups, groupLevels{k}));
    [localX, localY] = compactCloudPositions(radii(indices));
    x(indices) = localX;
    y(indices) = localY;
    groupRadii(k) = max(hypot(localX, localY) + radii(indices));
  end
  [groupX, groupY] = groupCloudPositions(groupRadii);
  for k = 1:numel(groupLevels)
    indices = find(strcmp(groups, groupLevels{k}));
    x(indices) = x(indices) + groupX(k);
    y(indices) = y(indices) + groupY(k);
  end
  if numel(groupLevels) == 2
    [x, y] = compactTwoBubbleCloudGroups(x, y, radii, groups, groupLevels);
  end
end
%=============================================================================
function [x, y] = compactTwoBubbleCloudGroups(x, y, radii, groups, groupLevels)
  first = find(strcmp(groups, groupLevels{1}));
  second = find(strcmp(groups, groupLevels{2}));
  if isempty(first) || isempty(second)
    return
  end
  shift = -Inf;
  for i = 1:numel(first)
    for j = 1:numel(second)
      leftIndex = first(i);
      rightIndex = second(j);
      shift = max(shift, x(leftIndex) + radii(leftIndex) + radii(rightIndex) - x(rightIndex));
    end
  end
  if isfinite(shift) && shift < 0
    x(second) = x(second) + shift;
  end
end
%=============================================================================
function [x, y] = compactCloudPositions(radii)
  if numel(radii) == 1
    x = 0;
    y = 0;
  else
    [x, y] = packedCloudPositions(radii);
  end
end
%=============================================================================
function [x, y] = groupCloudPositions(radii)
  n = numel(radii);
  x = zeros(n, 1);
  y = zeros(n, 1);
  if n == 1
    return
  elseif n == 2
    x(1) = -radii(1);
    x(2) = radii(2);
  elseif n == 3
    x(2) = radii(2);
    x(3) = -radii(3);
    centers = tangentCircleCenters(x(2), y(2), radii(2) + radii(1), ...
      x(3), y(3), radii(3) + radii(1));
    [x(1), y(1)] = selectPackedCenter(centers, 'upper');
  else
    [x, y] = packedCloudPositions(radii);
  end
  xmin = min(x - radii);
  xmax = max(x + radii);
  ymin = min(y - radii);
  ymax = max(y + radii);
  x = x - (xmin + xmax) / 2;
  y = y - (ymin + ymax) / 2;
end
%=============================================================================
function [x, y] = packedCloudPositions(radii)
  n = numel(radii);
  x = zeros(n, 1);
  y = zeros(n, 1);
  [~, order] = sort(-radii);
  x(order(1)) = -radii(order(1));
  placed = order(1);
  if n >= 2
    second = order(2);
    x(second) = radii(second);
    placed = [placed; second];
  end
  seedPairs = [1 2; 1 2; 2 3; 2 5; 2 6; 2 7; 1 4; 1 3];
  seedSelectors = {'upper', 'lower', 'right', 'right', 'lower', 'lower', 'lower', 'left'};
  seedCount = min(n, size(seedPairs, 1) + 2);
  for k = 3:seedCount
    idx = order(k);
    pair = seedPairs(k - 2, :);
    p = order(pair(1));
    q = order(pair(2));
    [x(idx), y(idx)] = seededPackedPosition(x, y, radii, placed, idx, p, q, ...
      seedSelectors{k - 2});
    placed = [placed; idx];
  end
  for k = seedCount + 1:n
    idx = order(k);
    [x(idx), y(idx)] = bestPackedPosition(x, y, radii, placed, radii(idx));
    placed = [placed; idx];
  end
end
%=============================================================================
function [bestX, bestY] = seededPackedPosition(x, y, radii, placed, idx, p, q, selector)
  centers = tangentCircleCenters(x(p), y(p), radii(p) + radii(idx), ...
    x(q), y(q), radii(q) + radii(idx));
  if isempty(centers)
    [bestX, bestY] = bestPackedPosition(x, y, radii, placed, radii(idx));
    return
  end
  [bestX, bestY] = selectPackedCenter(centers, selector);
  if ~isNonOverlappingPosition(bestX, bestY, radii(idx), x, y, radii, placed)
    [bestX, bestY] = bestPackedPosition(x, y, radii, placed, radii(idx));
  end
end
%=============================================================================
function [x, y] = selectPackedCenter(centers, selector)
  switch selector
    case 'upper'
      [~, idx] = max(centers(:, 2));
    case 'lower'
      [~, idx] = min(centers(:, 2));
    case 'left'
      [~, idx] = min(centers(:, 1));
    otherwise
      [~, idx] = max(centers(:, 1));
  end
  x = centers(idx, 1);
  y = centers(idx, 2);
end
%=============================================================================
function [bestX, bestY] = bestPackedPosition(x, y, radii, placed, radius)
  candidates = packedPositionCandidates(x, y, radii, placed, radius);
  bestScore = Inf;
  bestX = 0;
  bestY = 0;
  for k = 1:size(candidates, 1)
    cx = candidates(k, 1);
    cy = candidates(k, 2);
    if ~isNonOverlappingPosition(cx, cy, radius, x, y, radii, placed)
      continue
    end
    score = packedPositionScore(cx, cy, radius, x, y, radii, placed);
    if score < bestScore
      bestScore = score;
      bestX = cx;
      bestY = cy;
    end
  end
end
%=============================================================================
function candidates = packedPositionCandidates(x, y, radii, placed, radius)
  candidates = [];
  for i = 1:numel(placed)
    idx = placed(i);
    distance = radii(idx) + radius;
    candidates = [candidates; x(idx) + distance, y(idx); x(idx) - distance, y(idx); ...
      x(idx), y(idx) + distance; x(idx), y(idx) - distance];
  end
  for i = 1:numel(placed)
    for j = i + 1:numel(placed)
      p = placed(i);
      q = placed(j);
      candidates = [candidates; tangentCircleCenters(x(p), y(p), radii(p) + radius, ...
        x(q), y(q), radii(q) + radius)];
    end
  end
end
%=============================================================================
function centers = tangentCircleCenters(x1, y1, r1, x2, y2, r2)
  centers = [];
  dx = x2 - x1;
  dy = y2 - y1;
  d = hypot(dx, dy);
  if d <= eps
    return
  end
  a = (r1 ^ 2 - r2 ^ 2 + d ^ 2) / (2 * d);
  h2 = r1 ^ 2 - a ^ 2;
  if h2 < -1e-12
    return
  end
  h = sqrt(max(0, h2));
  xm = x1 + a * dx / d;
  ym = y1 + a * dy / d;
  ox = -dy * h / d;
  oy = dx * h / d;
  centers = [xm + ox, ym + oy; xm - ox, ym - oy];
end
%=============================================================================
function tf = isNonOverlappingPosition(cx, cy, radius, x, y, radii, placed)
  tf = true;
  for k = 1:numel(placed)
    idx = placed(k);
    if hypot(cx - x(idx), cy - y(idx)) < radius + radii(idx) - 1e-10
      tf = false;
      return
    end
  end
end
%=============================================================================
function score = packedPositionScore(cx, cy, radius, x, y, radii, placed)
  px = [x(placed); cx];
  py = [y(placed); cy];
  pr = [radii(placed); radius];
  width = max(px + pr) - min(px - pr);
  height = max(py + pr) - min(py - pr);
  score = width * height + 0.12 * (width - height) ^ 2 + 0.02 * hypot(cx, cy);
end
%=============================================================================
function updateBubbleCloudAxes(ax, x, y, radii, position)
  xMargin = 0.11;
  yMargin = 0.45;
  ax.XLim = [min(x - radii) - xMargin, max(x + radii) + xMargin];
  ax.YLim = [min(y - radii) - yMargin, max(y + radii) + yMargin];
  ax.XTick = [];
  ax.YTick = [];
  ax.Box = 'on';
  % the box laid out by the chart (a legend shrinks it again below)
  ax.Position = position;
  % the box frames the cloud, without ticks
  ax.XColor = [33 33 33] / 255;
  ax.YColor = [33 33 33] / 255;
end
%=============================================================================
function fitBubbleCloudLimits(ax, x, y, radii)
  % Like the chart update: once the legend has taken its room, the data box takes
  % the aspect of the axes box, so the plot fills it and the circles stay round.
  f = ancestor(ax, 'figure');
  pixels = ax.Position .* [f.Position(3:4) f.Position(3:4)];
  if any(pixels(3:4) <= 0)
    return
  end
  aspect = pixels(3) / pixels(4);
  margin = 0.12;
  xRange = [min(x - radii) - margin, max(x + radii) + margin];
  yRange = [min(y - radii) - margin, max(y + radii) + margin];
  xSpan = diff(xRange);
  ySpan = diff(yRange);
  if xSpan / ySpan >= aspect
    yRange = mean(yRange) + [-0.5 0.5] * (xSpan / aspect);
  else
    xRange = mean(xRange) + [-0.5 0.5] * (ySpan * aspect);
  end
  ax.XLim = xRange;
  ax.YLim = yRange;
  ax.PlotBoxAspectRatio = [aspect 1 1];
end
%=============================================================================
function updateBubbleCloudLegend(ax, bubbleHandles, groups, groupLevels, opts)
  levels = groupLevels;
  if numel(levels) <= 1 || isempty(levels{1})
    return
  end
  firstHandles = [];
  for k = 1:numel(levels)
    idx = find(strcmp(groups, levels{k}), 1);
    firstHandles = [firstHandles, line('Parent', ax, 'XData', NaN, 'YData', NaN, ...
      'LineStyle', 'none', 'Marker', 'o', ...
      'MarkerSize', 6, 'MarkerFaceColor', blendedFaceColor(bubbleHandles(idx)), ...
      'MarkerEdgeColor', bubbleHandles(idx).EdgeColor)];
  end
  lgd = legend(ax, firstHandles, levels);
  if ~isempty(opts.LegendTitle)
    title(lgd, opts.LegendTitle);
  end
  % The box gives up room only when the legend (width + 8pt gap + 16pt pad) does not fit
  % the right margin; the legend takes width + gap from the axes, so start that much wider.
  f = ancestor(ax, 'figure');
  W = f.Position(3);
  gap = 8 * 96 / 72;
  legendWidth = lgd.Position(3) * W;
  rightEdge = min((ax.Position(1) + ax.Position(3)) * W, W - legendWidth - 3 * gap);
  ax.Position(3) = (rightEdge + legendWidth + gap) / W - ax.Position(1);
  lgd.Location = 'northeastoutside';
end
%=============================================================================
function displayName = legendDisplayName(groups, k)
  if k == find(strcmp(groups, groups{k}), 1)
    displayName = groups{k};
  else
    displayName = '';
  end
end
%=============================================================================
function colors = groupColors(order, groups, groupLevels, faceColor)
  % 'flat' faces take the ColorOrder color of their group, in turn
  n = numel(groups);
  if ~ischar(faceColor) || ~strcmpi(faceColor, 'flat')
    colors = repmat(validatecolor(faceColor), n, 1);
    return
  end
  colors = zeros(n, 3);
  for k = 1:n
    idx = find(strcmp(groups{k}, groupLevels), 1);
    colors(k, :) = order(1 + mod(idx - 1, size(order, 1)), :);
  end
end
%=============================================================================
function color = blendedFaceColor(bubble)
  % the face color as it shows on white through FaceAlpha
  alpha = double(bubble.FaceAlpha);
  color = bubble.FaceColor * alpha + (1 - alpha);
end
%=============================================================================
