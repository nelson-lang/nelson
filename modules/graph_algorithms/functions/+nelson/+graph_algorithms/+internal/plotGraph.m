%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function h = plotGraph(G, directed, varargin)
  % plot(G), plot(G, LineSpec), plot(..., Name, Value), plot(ax, ...) for graph and digraph.
  args = varargin;
  ax = [];
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'axes')
    ax = args{1};
    args = args(2:end);
  end
  layoutOptionNames = {'Center', 'Iterations', 'WeightEffect', 'UseGravity', 'XStart', 'YStart', 'ZStart', 'Direction', 'Sources', 'Sinks', 'AssignLayers', 'Dimension'};
  % LineSpec: first text argument that is not a property name
  styleProps = {};
  if ~isempty(args) && (ischar(args{1}) || (isstring(args{1}) && isscalar(args{1}))) && mod(numel(args), 2) == 1
    [lineStyle, color, marker, msg] = colstyle(char(args{1}));
    if ~isempty(msg)
      error('Nelson:graph_algorithms:invalidLineSpec', _('Invalid LineSpec: %s.'), char(args{1}));
    end
    if ~isempty(lineStyle)
      styleProps = [styleProps, {'LineStyle', lineStyle}];
    end
    if ~isempty(marker)
      styleProps = [styleProps, {'Marker', marker}];
    end
    if ~isempty(color)
      styleProps = [styleProps, {'NodeColor', color, 'EdgeColor', color}];
    end
    args = args(2:end);
  end
  if mod(numel(args), 2) ~= 0
    error('Nelson:graph_algorithms:invalidPlotArguments', _('Name-value arguments must come in pairs.'));
  end
  method = 'auto';
  layoutOpts = {};
  props = {};
  xData = [];
  yData = [];
  zData = [];
  for k = 1:2:numel(args)
    name = args{k};
    if ~(ischar(name) || (isstring(name) && isscalar(name)))
      error('Nelson:graph_algorithms:invalidPlotArguments', _('Name-value arguments must come in pairs.'));
    end
    name = char(name);
    value = args{k + 1};
    if strcmpi(name, 'Layout')
      method = value;
    elseif any(strcmpi(name, layoutOptionNames))
      layoutOpts = [layoutOpts, {name, value}];
    elseif strcmpi(name, 'XData')
      xData = value;
    elseif strcmpi(name, 'YData')
      yData = value;
    elseif strcmpi(name, 'ZData')
      zData = value;
    else
      props = [props, {name, value}];
    end
  end
  n = numnodes(G);
  m = numedges(G);
  endNodes = G.EndNodesData;
  [weights, nodeNames] = nelson.graph_algorithms.internal.plotData(G);
  if ~isempty(xData) || ~isempty(yData)
    if numel(xData) ~= n || numel(yData) ~= n || (~isempty(zData) && numel(zData) ~= n)
      error('Nelson:graph_algorithms:invalidPlotCoordinates', _('XData, YData and ZData must have one value per node.'));
    end
    if ~isempty(layoutOpts) || ~strcmpi(char(method), 'auto')
      error('Nelson:graph_algorithms:layoutAndCoordinates', _('Layout and XData/YData cannot be given together.'));
    end
    x = double(xData(:));
    y = double(yData(:));
    z = double(zData(:));
    edgeCoords = {};
  else
    [x, y, z, edgeCoords] = nelson.graph_algorithms.internal.layoutCoords(n, endNodes, directed, weights, nodeNames, method, layoutOpts{:});
  end
  if isempty(nodeNames)
    nodeLabels = arrayfun(@(k) sprintf('%d', k), 1:n, 'UniformOutput', false);
  else
    nodeLabels = reshape(nodeNames, 1, []);
  end
  if isempty(weights)
    edgeLabels = arrayfun(@(k) sprintf('%d', k), 1:m, 'UniformOutput', false);
  else
    edgeLabels = arrayfun(@(w) num2str(w), reshape(weights, 1, []), 'UniformOutput', false);
  end
  ax = newplot(ax);
  showArrows = 'off';
  directedValue = 'off';
  if directed
    showArrows = 'on';
    directedValue = 'on';
  end
  markerSize = 4;
  arrowSize = 7;
  if n > 100
    markerSize = 2;
    if directed
      arrowSize = 4;
    end
  end
  is3d = ~isempty(z);
  if ~is3d
    % 2-D layouts have a zero ZData
    z = zeros(n, 1);
  end
  if isempty(weights)
    weights = zeros(0, 1);
  end
  h = nelson.graphics.internal.graphplot('Parent', ax, 'XData', reshape(x, 1, []), 'YData', reshape(y, 1, []), ...
    'ZData', reshape(z, 1, []), 'EdgeEndNodes', endNodes, 'EdgeCoordinates', edgeCoords, ...
    'GraphDirected', directedValue, 'ShowArrows', showArrows, 'EdgeWeights', reshape(weights, 1, []), ...
    'NodeLabelAuto', nodeLabels, 'EdgeLabelAuto', edgeLabels, 'MarkerSize', markerSize, 'ArrowSize', arrowSize);
  if n > 100
    set(h, 'NodeLabel', {}, 'NodeLabelMode', 'manual');
  end
  if is3d
    view(ax, 3);
  end
  % the box is drawn; a drawing placed by a layout in a new axes shows no ticks
  set(ax, 'Box', 'on');
  if ~ishold(ax) && isempty(xData)
    set(ax, 'XTick', [], 'YTick', [], 'ZTick', []);
  end
  if ~isempty(styleProps)
    set(h, styleProps{:});
  end
  if ~isempty(props)
    set(h, props{:});
  end
end
%=============================================================================
