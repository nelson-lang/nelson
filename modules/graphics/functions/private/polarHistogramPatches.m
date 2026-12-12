%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Draws the sectors (bar style) or the outline (stairs style) of a polar
% histogram from the live properties of its histogram object h.
function patches = polarHistogramPatches(ax, h)
  values = h.Values;
  edges = h.BinEdges;
  if isempty(values) || numel(edges) ~= numel(values) + 1
    patches = gobjects(1, 0);
    return
  end
  seriesColor = ax.ColorOrder(1, :);
  faceColor = resolvedColor(h.FaceColor, seriesColor);
  edgeColor = resolvedColor(h.EdgeColor, seriesColor);
  common = {'Parent', ax, 'EdgeColor', edgeColor, 'EdgeAlpha', h.EdgeAlpha, ...
    'LineStyle', h.LineStyle, 'LineWidth', h.LineWidth, 'Visible', h.Visible, ...
    'FaceLighting', 'none', 'EdgeLighting', 'none'};
  if strcmp(h.DisplayStyle, 'stairs')
    [x, y] = stairsOutline(values, edges);
    patches = nelson.graphics.internal.patch('XData', x, 'YData', y, 'FaceColor', 'none', common{:});
    return
  end
  patches = gobjects(1, numel(values));
  for k = 1:numel(values)
    theta = linspace(edges(k), edges(k + 1), 12);
    radius = values(k) * ones(size(theta));
    x = [0, radius .* cos(theta), 0];
    y = [0, radius .* sin(theta), 0];
    patches(k) = nelson.graphics.internal.patch('XData', x, 'YData', y, 'FaceColor', faceColor, ...
      'FaceAlpha', h.FaceAlpha, common{:});
  end
end
%=============================================================================
function color = resolvedColor(value, seriesColor)
  color = value;
  if ischar(value) && strcmp(value, 'auto')
    color = seriesColor;
  end
end
%=============================================================================
function [x, y] = stairsOutline(values, edges)
  % One arc per bin joined by radial steps; a partial circle starts and ends at the center.
  theta = [];
  radius = [];
  for k = 1:numel(values)
    t = linspace(edges(k), edges(k + 1), 12);
    theta = [theta, t];
    radius = [radius, values(k) * ones(size(t))];
  end
  if abs(edges(end) - edges(1) - 2 * pi) > 1e-10
    theta = [edges(1), theta, edges(end)];
    radius = [0, radius, 0];
  end
  x = radius .* cos(theta);
  y = radius .* sin(theta);
end
%=============================================================================
