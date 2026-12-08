%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Shows or hides the chart legend of a stacked plot: one entry per input
% source, above the first panel; the panels share the room left below it.
% Used by stackedplot.m (creation) and stackedplotRefresh.m.
function stackedplotChartLegend(s)
  axesHandles = panelAxes(s);
  if isempty(axesHandles)
    return
  end
  firstAxes = axesHandles(1);
  delete(findall(firstAxes, 'Tag', 'StackedplotLegendToken'));
  labels = s.LegendLabels;
  if ischar(labels)
    labels = {labels};
  end
  topEdge = 0.925;
  if ~strcmp(char(s.LegendVisible), 'on') || isempty(labels) || ~iscellstr(labels)
    if ~firstPanelLegendWanted(s)
      legend(firstAxes, 'off');
    end
    layoutPanels(axesHandles, topEdge);
    return
  end
  colors = firstAxes.ColorOrder;
  tokens = [];
  for k = 1:numel(labels)
    color = colors(1 + mod(k - 1, size(colors, 1)), :);
    % a token with no data: the legend shows a square per source
    tokens(end + 1) = line(firstAxes, NaN, NaN, 'LineStyle', 'none', 'Marker', 's', ...
      'MarkerSize', 5, 'MarkerFaceColor', color, 'MarkerEdgeColor', color, ...
      'Tag', 'StackedplotLegendToken');
  end
  lgd = legend(firstAxes, tokens, labels, 'Orientation', lower(char(s.LegendOrientation)), ...
    'FontSize', s.FontSize);
  lgd.Units = 'normalized';
  legendPosition = lgd.Position;
  panelPosition = firstAxes.Position;
  legendPosition(1) = panelPosition(1);
  legendPosition(2) = topEdge - legendPosition(4);
  lgd.Position = legendPosition;
  % 15 points separate the legend from the first panel
  fig = ancestor(firstAxes, 'figure');
  figureHeight = fig.Position(4) * 72 / 96;
  layoutPanels(axesHandles, legendPosition(2) - 15 / max(figureHeight, 1));
end
%=============================================================================
function axesHandles = panelAxes(s)
  axesHandles = [];
  children = s.Children;
  for k = 1:numel(children)
    if isgraphics(children(k), 'axes')
      axesHandles = [axesHandles, children(k)];
    end
  end
end
%=============================================================================
function tf = firstPanelLegendWanted(s)
  tf = false;
  axesProperties = s.AxesProperties;
  if isempty(axesProperties) || ~(isstruct(axesProperties) || isobject(axesProperties))
    return
  end
  props = axesProperties(1);
  if (isstruct(props) && isfield(props, 'LegendVisible')) || (isobject(props) && isprop(props, 'LegendVisible'))
    tf = strcmp(char(props.LegendVisible), 'on');
  end
end
%=============================================================================
function layoutPanels(axesHandles, topEdge)
  % the panels keep their column and share the height down to the bottom edge;
  % the gap between two panels is a tenth of the panel pitch
  n = numel(axesHandles);
  bottom = 0.11;
  gapFraction = 0.1;
  pitch = (topEdge - bottom) / (n - gapFraction);
  height = pitch * (1 - gapFraction);
  gap = pitch - height;
  for k = 1:n
    position = axesHandles(k).Position;
    position(2) = topEdge - k * height - (k - 1) * gap;
    position(4) = height;
    axesHandles(k).Position = position;
  end
end
%=============================================================================
