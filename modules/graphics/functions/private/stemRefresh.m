%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Draws a stem again after one of its properties is dot-set. The C++ set
% builtin calls this with the stem; the marker line and the stem line drawn
% for it take the live values of the stem.
function stemRefresh(h)
  if numel(h) ~= 1 || ~isgraphics(h, 'stem')
    return
  end
  state = h.RendererState;
  if ~isstruct(state) || ~isfield(state, 'MarkerLine') || ~isfield(state, 'Renderer')
    return
  end
  renderer = state.Renderer;
  markerLine = state.MarkerLine;
  if ~isgraphics(renderer) || ~isgraphics(markerLine)
    return
  end
  stemLine = [];
  children = renderer.Children;
  for k = 1:numel(children)
    if ~isequal(children(k), markerLine)
      stemLine = children(k);
    end
  end
  color = h.Color;
  X = h.XData;
  Y = h.YData;
  % An automatic face takes the resolved edge colour, 'none' included.
  edgeColor = resolvedMarkerColor(h.MarkerEdgeColor, color);
  set(markerLine, 'XData', X, 'YData', Y, 'Color', color, 'Marker', h.Marker, ...
    'MarkerSize', h.MarkerSize, 'LineWidth', h.LineWidth, 'MarkerEdgeColor', edgeColor, ...
    'MarkerFaceColor', resolvedMarkerColor(h.MarkerFaceColor, edgeColor));
  if isempty(stemLine)
    return
  end
  n = numel(X);
  stemX = reshape([X(:).'; X(:).'; NaN(1, n)], [], 1);
  stemY = reshape([h.BaseValue * ones(1, n); Y(:).'; NaN(1, n)], [], 1);
  set(stemLine, 'XData', stemX, 'YData', stemY, 'Color', color, ...
    'LineStyle', h.LineStyle, 'LineWidth', h.LineWidth);
end
%=============================================================================
function value = resolvedMarkerColor(value, color)
  if ischar(value) && strcmp(value, 'auto')
    value = color;
  end
end
%=============================================================================
