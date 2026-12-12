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
  [stemLine, brushLines] = rendererLines(renderer, markerLine);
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
  if ~isempty(brushLines)
    delete(brushLines);
  end
  drawBrushedStems(h, renderer);
end
%=============================================================================
function [stemLine, brushLines] = rendererLines(renderer, markerLine)
  % the stem line, and the lines drawn over the brushed stems
  stemLine = [];
  children = renderer.Children;
  brushed = arrayfun(@(child) startsWith(child.Tag, 'Brushed'), children);
  brushLines = children(brushed);
  others = children(~brushed & ~arrayfun(@(child) isequal(child, markerLine), children));
  if ~isempty(others)
    stemLine = others(end);
  end
end
%=============================================================================
function drawBrushedStems(h, renderer)
  % a brushed stem is drawn over in a wide opaque stroke of the brush color, its
  % marker filled with that color
  brushData = h.BrushData;
  X = h.XData;
  Y = h.YData;
  brushed = false(size(X));
  n = min(numel(brushData), numel(X));
  brushed(1:n) = brushData(1:n) ~= 0;
  if ~any(brushed)
    return
  end
  color = get(h, 'BrushColor');
  Xb = X(brushed);
  Yb = Y(brushed);
  count = numel(Xb);
  stemX = reshape([Xb(:).'; Xb(:).'; NaN(1, count)], [], 1);
  stemY = reshape([h.BaseValue * ones(1, count); Yb(:).'; NaN(1, count)], [], 1);
  nelson.graphics.internal.line('Parent', renderer, 'XData', stemX, 'YData', stemY, 'Color', color, ...
    'LineWidth', 4, 'Tag', 'BrushedStems');
  if ~strcmp(h.Marker, 'none')
    nelson.graphics.internal.line('Parent', renderer, 'XData', Xb, 'YData', Yb, 'LineStyle', 'none', ...
      'Marker', h.Marker, 'MarkerSize', h.MarkerSize, 'LineWidth', h.LineWidth, ...
      'MarkerEdgeColor', color, 'MarkerFaceColor', color, 'Tag', 'BrushedMarkers');
  end
end
%=============================================================================
function value = resolvedMarkerColor(value, color)
  if ischar(value) && strcmp(value, 'auto')
    value = color;
  end
end
%=============================================================================
