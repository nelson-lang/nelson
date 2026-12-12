%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Draws the markers of a polar scatter from the live properties of its scatter
% object h: one line when every marker shares its size and colour, one line per
% marker otherwise. The jitter draws are kept in the state of h, so a property
% change does not move the points.
function [lines, state] = polarScatterRenderLines(ax, h, state)
  theta = double(h.ThetaData(:));
  radius = double(h.RData(:));
  n = numel(theta);
  if ~isfield(state, 'JitterDraws') || size(state.JitterDraws, 1) ~= n
    state.JitterDraws = rand(n, 2) - 0.5;
  end
  theta = jittered(theta, h.ThetaJitter, h.ThetaJitterWidth, h.ThetaJitterDirection, state.JitterDraws(:, 1));
  radius = jittered(radius, h.RJitter, h.RJitterWidth, h.RJitterDirection, state.JitterDraws(:, 2));
  color = pointColors(ax, h.CData, n);
  markerSizes = markerSizeFromSizeData(h.SizeData, n);
  perPointColor = size(color, 1) == n && n > 1;
  common = {'Parent', ax, 'XData', [], 'YData', [], 'LineStyle', 'none', ...
    'Marker', h.Marker, 'LineWidth', h.LineWidth, 'Visible', h.Visible, 'HandleVisibility', 'off'};
  if isscalar(markerSizes) && ~perPointColor
    lines = nelson.graphics.internal.line(common{:}, 'ThetaData', theta, 'RData', radius, ...
      'MarkerSize', markerSizes, 'Color', color(1, :), ...
      'MarkerEdgeColor', markerColor(h.MarkerEdgeColor, color(1, :), ax), ...
      'MarkerFaceColor', markerColor(h.MarkerFaceColor, color(1, :), ax));
  else
    if isscalar(markerSizes)
      markerSizes = repmat(markerSizes, 1, n);
    end
    lines = gobjects(1, n);
    for k = 1:n
      pointColor = color(min(k, size(color, 1)), :);
      lines(k) = nelson.graphics.internal.line(common{:}, 'ThetaData', theta(k), 'RData', radius(k), ...
        'MarkerSize', markerSizes(k), 'Color', pointColor, ...
        'MarkerEdgeColor', markerColor(h.MarkerEdgeColor, pointColor, ax), ...
        'MarkerFaceColor', markerColor(h.MarkerFaceColor, pointColor, ax));
    end
  end
end
%=============================================================================
function values = jittered(values, kind, width, direction, draws)
  % Uniform offsets over the jitter width, centered unless one direction is asked.
  if ~ischar(kind) || strcmp(kind, 'none') || isempty(values)
    return
  end
  offsets = draws * width;
  switch direction
    case 'positive'
      offsets = abs(offsets);
    case 'negative'
      offsets = -abs(offsets);
  end
  values = values + offsets;
end
%=============================================================================
function color = markerColor(value, pointColor, ax)
  color = value;
  if ischar(value)
    switch value
      case 'flat'
        color = pointColor;
      case 'auto'
        color = ax.Color;
    end
  end
end
%=============================================================================
function markerSize = markerSizeFromSizeData(sizeData, n)
  if isempty(sizeData)
    sizeData = 36;
  end
  markerSize = sqrt(double(sizeData(:).'));
  if ~isscalar(markerSize) && numel(markerSize) ~= n
    markerSize = markerSize(1);
  end
end
%=============================================================================
function rgb = pointColors(ax, color, n)
  % Scalar colour data maps through the colormap of the figure, like a numeric C.
  rgb = double(color);
  if isempty(rgb)
    rgb = ax.ColorOrder(1, :);
    return
  end
  if size(rgb, 2) == 3 && (size(rgb, 1) == n || size(rgb, 1) == 1)
    return
  end
  if isvector(rgb) && numel(rgb) == n
    cmap = get(ancestor(ax, 'figure'), 'Colormap');
    lo = min(rgb(:));
    hi = max(rgb(:));
    if ~(hi > lo)
      hi = lo + 1;
    end
    m = size(cmap, 1);
    idx = round((rgb(:) - lo) / (hi - lo) * (m - 1)) + 1;
    rgb = cmap(min(max(idx, 1), m), :);
    return
  end
  rgb = ax.ColorOrder(1, :);
end
%=============================================================================
