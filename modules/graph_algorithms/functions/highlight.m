%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function highlight(H, varargin)
  % highlight(H, nodeIDs), highlight(H, G), highlight(H, s, t), highlight(..., Name, Value)
  % Changes the style of some nodes and edges of a GraphPlot.
  [n, endNodes, nodeNames] = nelson.graph_algorithms.internal.graphPlotCheck(H);
  m = size(endNodes, 1);
  directed = strcmp(char(get(H, 'GraphDirected')), 'on');
  nodeOptions = {'NodeColor', 'Marker', 'MarkerSize', 'NodeLabelColor', 'NodeFontName', 'NodeFontSize', 'NodeFontWeight', 'NodeFontAngle'};
  edgeOptions = {'EdgeColor', 'LineStyle', 'LineWidth', 'ArrowSize', 'ArrowPosition', 'EdgeLabelColor', 'EdgeFontName', 'EdgeFontSize', 'EdgeFontWeight', 'EdgeFontAngle'};
  allOptions = [nodeOptions, edgeOptions, {'Edges'}];
  % positional arguments end at the first option name
  args = varargin;
  firstOption = numel(args) + 1;
  for k = 1:numel(args)
    if (ischar(args{k}) || (isstring(args{k}) && isscalar(args{k}))) && any(strcmpi(char(args{k}), allOptions)) && mod(numel(args) - k, 2) == 1
      firstOption = k;
      break
    end
  end
  positional = args(1:firstOption - 1);
  options = args(firstOption:end);
  nodes = [];
  edges = [];
  pathEdges = [];
  switch numel(positional)
    case 0
    case 1
      target = positional{1};
      if isa(target, 'graph') || isa(target, 'digraph')
        if numnodes(target) ~= n
          error('Nelson:graph_algorithms:highlightGraphMismatch', _('The graph must have the same nodes as the plotted graph.'));
        end
        sub = target.EndNodesData;
        for k = 1:size(sub, 1)
          edges = [edges; nelson.graph_algorithms.internal.graphPlotPairEdges(endNodes, sub(k, 1), sub(k, 2), directed)];
        end
        nodes = (1:n).';
      else
        nodes = nelson.graph_algorithms.internal.graphPlotNodeIndex(target, n, nodeNames);
        % edge options apply to the edges between consecutive nodes
        for k = 1:numel(nodes) - 1
          pathEdges = [pathEdges; nelson.graph_algorithms.internal.graphPlotPairEdges(endNodes, nodes(k), ...
            nodes(k + 1), directed)];
        end
      end
    case 2
      s = nelson.graph_algorithms.internal.graphPlotNodeIndex(positional{1}, n, nodeNames);
      t = nelson.graph_algorithms.internal.graphPlotNodeIndex(positional{2}, n, nodeNames);
      if numel(s) ~= numel(t)
        error('Nelson:graph_algorithms:endNodesMismatch', _('s and t must have the same number of elements.'));
      end
      for k = 1:numel(s)
        edges = [edges; nelson.graph_algorithms.internal.graphPlotPairEdges(endNodes, s(k), t(k), directed)];
      end
    otherwise
      error('Nelson:graph_algorithms:invalidSyntax', _('Wrong number of input arguments.'));
  end
  nodeSettings = {};
  edgeSettings = {};
  for k = 1:2:numel(options)
    name = allOptions{find(strcmpi(char(options{k}), allOptions), 1)};
    value = options{k + 1};
    if strcmp(name, 'Edges')
      edges = [edges; nelson.graph_algorithms.internal.graphPlotEdgeIndex(value, m)];
    elseif any(strcmp(name, nodeOptions))
      nodeSettings = [nodeSettings, {name, value}];
    else
      edgeSettings = [edgeSettings, {name, value}];
    end
  end
  nodes = unique(nodes(:));
  if isempty(nodeSettings) && isempty(edgeSettings)
    % default: markers twice as large, edges 2 points wider
    edges = unique(edges(:));
    if ~isempty(nodes)
      sizes = perElement(get(H, 'MarkerSize'), n);
      sizes(nodes) = 2 * sizes(nodes);
      set(H, 'MarkerSize', sizes);
    end
    if ~isempty(edges)
      widths = perElement(get(H, 'LineWidth'), m);
      widths(edges) = widths(edges) + 2;
      set(H, 'LineWidth', widths);
    end
    return
  end
  edges = unique([edges(:); pathEdges(:)]);
  applySettings(H, nodeSettings, nodes, n, 'NodeCData');
  applySettings(H, edgeSettings, edges, m, 'EdgeCData');
end
%=============================================================================
function applySettings(H, settings, selection, count, cdataName)
  if isempty(selection)
    return
  end
  for k = 1:2:numel(settings)
    name = settings{k};
    value = settings{k + 1};
    switch name
      case {'NodeColor', 'EdgeColor', 'NodeLabelColor', 'EdgeLabelColor'}
        rgb = toRGB(value);
        colors = perElementColor(H, name, count, cdataName);
        colors(selection, :) = repmat(rgb, numel(selection), 1);
        set(H, name, colors);
      case {'Marker', 'LineStyle', 'NodeFontWeight', 'NodeFontAngle', 'EdgeFontWeight', 'EdgeFontAngle'}
        if ~(ischar(value) || (isstring(value) && isscalar(value)))
          error('Nelson:graph_algorithms:invalidHighlightValue', _('%s must be a character vector or a string.'), name);
        end
        current = get(H, name);
        if ischar(current)
          current = repmat({current}, 1, count);
        end
        current(selection) = {char(value)};
        set(H, name, current);
      case {'MarkerSize', 'LineWidth', 'ArrowSize', 'ArrowPosition', 'NodeFontSize', 'EdgeFontSize'}
        if ~(isnumeric(value) && isscalar(value))
          error('Nelson:graph_algorithms:invalidHighlightValue', _('%s must be a numeric scalar.'), name);
        end
        current = perElement(get(H, name), count);
        current(selection) = double(value);
        set(H, name, current);
      otherwise
        % font names are shared by every element
        set(H, name, value);
    end
  end
end
%=============================================================================
function values = perElement(values, count)
  % one value per element, as a row vector
  values = double(reshape(values, 1, []));
  if numel(values) == 1
    values = repmat(values, 1, count);
  end
end
%=============================================================================
function rgb = toRGB(value)
  if isnumeric(value) && numel(value) == 3
    rgb = double(reshape(value, 1, 3));
    return
  end
  names = {'r', 'red', [1 0 0]; 'g', 'green', [0 1 0]; 'b', 'blue', [0 0 1]; 'c', 'cyan', [0 1 1]; ...
    'm', 'magenta', [1 0 1]; 'y', 'yellow', [1 1 0]; 'k', 'black', [0 0 0]; 'w', 'white', [1 1 1]};
  if ischar(value) || (isstring(value) && isscalar(value))
    value = lower(char(value));
    for k = 1:size(names, 1)
      if strcmp(value, names{k, 1}) || strcmp(value, names{k, 2})
        rgb = names{k, 3};
        return
      end
    end
    if numel(value) == 7 && value(1) == '#'
      rgb = [hex2dec(value(2:3)), hex2dec(value(4:5)), hex2dec(value(6:7))] / 255;
      return
    end
    if numel(value) == 4 && value(1) == '#'
      rgb = [hex2dec(value([2 2])), hex2dec(value([3 3])), hex2dec(value([4 4]))] / 255;
      return
    end
  end
  error('Nelson:graph_algorithms:invalidHighlightColor', _('Color must be a color name, a hexadecimal color code or an RGB triplet.'));
end
%=============================================================================
function colors = perElementColor(H, name, count, cdataName)
  current = get(H, name);
  if isnumeric(current) && size(current, 1) == count && count > 1
    colors = double(current);
    return
  end
  if isnumeric(current) && numel(current) == 3
    colors = repmat(double(reshape(current, 1, 3)), count, 1);
    return
  end
  colors = repmat([0.066 0.443 0.745], count, 1);
  if ischar(current) && strcmp(current, 'flat') && any(strcmp(name, {'NodeColor', 'EdgeColor'}))
    % colors of the colormap, as drawn
    cdata = double(get(H, cdataName));
    ax = ancestor(H, 'axes');
    if ~isempty(cdata) && ~isempty(ax)
      cmap = colormap(ax);
      clim = get(ax, 'CLim');
      len = size(cmap, 1);
      for k = 1:count
        v = cdata(min(k, numel(cdata)));
        idx = 1;
        if clim(2) > clim(1) && isfinite(v)
          idx = min(max(floor((v - clim(1)) / (clim(2) - clim(1)) * len), 0), len - 1) + 1;
        end
        colors(k, :) = cmap(idx, :);
      end
    end
  end
end
%=============================================================================
