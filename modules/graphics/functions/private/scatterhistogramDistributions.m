%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Draws the marginal distributions of a scatter histogram chart in its two
% histogram axes: a histogram of each group, or its smoothed density for the
% 'smooth' HistogramDisplayStyle.
% Used by scatterhistogram.m (creation) and scatterhistogramRefresh.m (new style).
function [xHandles, yHandles] = scatterhistogramDistributions(axTop, axRight, xValues, yValues, opts, groups, colors)
  xHandles = [];
  yHandles = [];
  % each group adds one more series to the axes: they are held for the whole loop
  savedTop = axTop.NextPlot;
  savedRight = axRight.NextPlot;
  axTop.NextPlot = 'add';
  axRight.NextPlot = 'add';
  xRange = finiteRange(xValues);
  yRange = finiteRange(yValues);
  for k = 1:groups.Count
    indices = groups.Index == k;
    xHandles = [xHandles, distribution(axTop, xValues(indices), xRange, opts, colors(k, :), k, groups, false)];
    yHandles = [yHandles, distribution(axRight, yValues(indices), yRange, opts, colors(k, :), k, groups, true)];
  end
  axTop.NextPlot = savedTop;
  axRight.NextPlot = savedRight;
end
%=============================================================================
function h = distribution(ax, values, range, opts, color, groupIndex, groups, horizontal)
  set(ancestor(ax, 'figure'), 'CurrentAxes', ax);
  lineArgs = {'LineWidth', cycledNumericValue(opts.LineWidth, groupIndex), ...
    'LineStyle', cycledCellValue(opts.LineStyle, groupIndex), ...
    'DisplayName', groups.Labels{groupIndex}};
  if strcmp(opts.HistogramDisplayStyle, 'smooth')
    [points, density] = smoothDensity(values, range);
    if horizontal
      h = line(ax, density, points, 'Color', color, lineArgs{:});
    else
      h = line(ax, points, density, 'Color', color, lineArgs{:});
    end
    return
  end
  % bars take the series colour with a dark grey outline, stairs the series colour
  if strcmp(opts.HistogramDisplayStyle, 'bar')
    colorArgs = {'FaceColor', color, 'EdgeColor', [0.129 0.129 0.129]};
  else
    colorArgs = {'EdgeColor', color};
  end
  orientationArgs = {};
  if horizontal
    orientationArgs = {'Orientation', 'horizontal'};
  end
  binArgs = binArguments(opts, groupIndex, horizontal);
  h = histogram(ax, values(isfinite(values)), binArgs{:}, 'Normalization', 'probability', ...
    'DisplayStyle', opts.HistogramDisplayStyle, orientationArgs{:}, colorArgs{:}, lineArgs{:});
end
%=============================================================================
function [points, density] = smoothDensity(values, range)
  % normal kernel density of the values, its bandwidth from their median absolute
  % deviation (their range when it is zero), evaluated at 1201 points over the range
  % of the data of every group widened by a tenth on each side
  values = double(values(:));
  values = values(isfinite(values));
  points = [];
  density = [];
  if isempty(values)
    return
  end
  n = numel(values);
  sigma = median(abs(values - median(values))) / 0.6745;
  if ~(sigma > 0)
    sigma = max(values) - min(values);
  end
  if sigma > 0
    bandwidth = sigma * (4 / (3 * n)) ^ (1 / 5);
  else
    bandwidth = 1;
  end
  span = range(2) - range(1);
  if span > 0
    points = linspace(range(1) - 0.1 * span, range(2) + 0.1 * span, 1201);
  else
    % a single value: 100 points within three bandwidths of it
    points = linspace(range(1) - 3 * bandwidth, range(2) + 3 * bandwidth, 100);
  end
  density = zeros(size(points));
  blockSize = 256;
  for first = 1:blockSize:n
    block = values(first:min(n, first + blockSize - 1));
    z = (points - block) / bandwidth;
    density = density + sum(exp(-0.5 * z .^ 2), 1);
  end
  density = density / (n * bandwidth * sqrt(2 * pi));
end
%=============================================================================
function range = finiteRange(values)
  values = double(values(isfinite(values)));
  if isempty(values)
    range = [0 0];
  else
    range = [min(values), max(values)];
  end
end
%=============================================================================
function args = binArguments(opts, groupIndex, horizontal)
  if isempty(opts.BinWidths) && isempty(opts.NumBins)
    % automatic binning, as histogram chooses it
    args = {};
  elseif isempty(opts.BinWidths)
    numBins = opts.NumBins;
    row = 1 + horizontal;
    if size(numBins, 2) == 1
      args = {numBins(row)};
    else
      args = {numBins(row, 1 + mod(groupIndex - 1, size(numBins, 2)))};
    end
  else
    row = 1 + horizontal;
    widths = opts.BinWidths;
    if isscalar(widths)
      width = widths;
    elseif isvector(widths)
      width = widths(min(row, numel(widths)));
    else
      width = widths(row, 1 + mod(groupIndex - 1, size(widths, 2)));
    end
    args = {'BinWidth', width};
  end
end
%=============================================================================
function value = cycledCellValue(values, index)
  value = values{1 + mod(index - 1, numel(values))};
end
%=============================================================================
function value = cycledNumericValue(values, index)
  value = values(1 + mod(index - 1, numel(values)));
end
%=============================================================================
