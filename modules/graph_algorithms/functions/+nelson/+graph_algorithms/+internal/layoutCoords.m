%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, y, z, edgeCoords, method] = layoutCoords(n, endNodes, directed, weights, nodeNames, method, varargin)
  % Validates a layout method and its options, then runs the layout of the graph core.
  % nodeNames: cell of node names (empty when the nodes have no names).
  % z is empty for 2-D methods; edgeCoords is a numedges-by-1 cell of polylines.
  methods = {'auto', 'circle', 'force', 'layered', 'subspace', 'force3', 'subspace3'};
  if ~(ischar(method) || (isstring(method) && isscalar(method)))
    error('Nelson:graph_algorithms:invalidLayoutMethod', _('Layout method must be one of: %s.'), strjoin(methods, ', '));
  end
  k = find(strcmpi(char(method), methods), 1);
  if isempty(k)
    error('Nelson:graph_algorithms:invalidLayoutMethod', _('Layout method must be one of: %s.'), strjoin(methods, ', '));
  end
  method = methods{k};
  switch method
    case 'circle'
      allowed = {'Center'};
    case 'force'
      allowed = {'Iterations', 'WeightEffect', 'UseGravity', 'XStart', 'YStart'};
    case 'force3'
      allowed = {'Iterations', 'WeightEffect', 'UseGravity', 'XStart', 'YStart', 'ZStart'};
    case 'layered'
      allowed = {'Direction', 'Sources', 'Sinks', 'AssignLayers'};
    case {'subspace', 'subspace3'}
      allowed = {'Dimension'};
    otherwise
      allowed = {};
  end
  if mod(numel(varargin), 2) ~= 0
    error('Nelson:graph_algorithms:invalidLayoutOption', _('Layout options must be name-value pairs.'));
  end
  opts = {};
  for p = 1:2:numel(varargin)
    name = varargin{p};
    value = varargin{p + 1};
    if ~(ischar(name) || (isstring(name) && isscalar(name)))
      error('Nelson:graph_algorithms:invalidLayoutOption', _('Layout options must be name-value pairs.'));
    end
    q = find(strcmpi(char(name), allowed), 1);
    if isempty(q)
      error('Nelson:graph_algorithms:invalidLayoutOptionForMethod', _('''%s'' is not a valid option for the ''%s'' layout.'), char(name), method);
    end
    name = allowed{q};
    switch name
      case 'Center'
        value = layoutNodes(value, n, nodeNames, name);
        if numel(value) ~= 1
          error('Nelson:graph_algorithms:invalidLayoutCenter', _('Center must be a single node.'));
        end
      case {'Sources', 'Sinks'}
        value = layoutNodes(value, n, nodeNames, name);
      case 'Iterations'
        if ~(isnumeric(value) && isscalar(value) && isreal(value) && value >= 1 && value == fix(value))
          error('Nelson:graph_algorithms:invalidLayoutIterations', _('Iterations must be a positive integer.'));
        end
        value = double(value);
      case 'WeightEffect'
        value = layoutChoice(value, {'none', 'direct', 'inverse'}, name);
        if ~strcmp(value, 'none') && isempty(weights)
          error('Nelson:graph_algorithms:layoutWeightsRequired', _('WeightEffect requires a Weight variable in the Edges table.'));
        end
        if ~strcmp(value, 'none') && any(weights(:) <= 0)
          error('Nelson:graph_algorithms:layoutWeightsPositive', _('WeightEffect requires positive edge weights.'));
        end
      case 'UseGravity'
        if ischar(value) || isstring(value)
          value = strcmpi(char(value), 'on');
        elseif ~(islogical(value) || isnumeric(value)) || ~isscalar(value)
          error('Nelson:graph_algorithms:invalidLayoutGravity', _('UseGravity must be true, false, ''on'' or ''off''.'));
        end
        value = logical(value);
      case {'XStart', 'YStart', 'ZStart'}
        if ~(isnumeric(value) && isreal(value) && numel(value) == n)
          error('Nelson:graph_algorithms:invalidLayoutStart', _('%s must be a real vector with one value per node.'), name);
        end
        value = double(value(:));
      case 'Direction'
        value = layoutChoice(value, {'down', 'up', 'left', 'right'}, name);
      case 'AssignLayers'
        value = layoutChoice(value, {'auto', 'asap', 'alap'}, name);
      case 'Dimension'
        lowest = 2;
        if strcmp(method, 'subspace3')
          lowest = 3;
        end
        if ~(isnumeric(value) && isscalar(value) && isreal(value) && value == fix(value) && value >= lowest && value <= max(n, lowest))
          error('Nelson:graph_algorithms:invalidLayoutDimension', _('Dimension must be an integer between %d and the number of nodes.'), lowest);
        end
        value = double(value);
    end
    opts = [opts, {name, value}];
  end
  names = opts(1:2:end);
  if any(strcmp(names, 'XStart')) ~= any(strcmp(names, 'YStart'))
    error('Nelson:graph_algorithms:invalidLayoutStart', _('XStart and YStart must be given together.'));
  end
  if any(strcmp(names, 'ZStart')) && ~any(strcmp(names, 'XStart'))
    error('Nelson:graph_algorithms:invalidLayoutStart', _('ZStart requires XStart and YStart.'));
  end
  if isempty(weights)
    weights = zeros(0, 1);
  end
  s = endNodes(:, 1);
  t = endNodes(:, 2);
  [x, y, z, edgeCoords, method] = nelson.graph_algorithms.internal.layout(method, n, s, t, directed, 'Weights', double(weights(:)), opts{:});
  if ~any(strcmp(method, {'force3', 'subspace3'}))
    z = zeros(0, 1);
  end
end
%=============================================================================
function idx = layoutNodes(value, n, nodeNames, name)
  if islogical(value)
    if numel(value) ~= n
      error('Nelson:graph_algorithms:invalidLayoutNodes', _('%s must be node indices, node names or a logical vector with one value per node.'), name);
    end
    idx = find(value(:));
    return
  end
  if isnumeric(value)
    idx = double(value(:));
    if any(idx < 1 | idx > n | idx ~= fix(idx))
      error('Nelson:graph_algorithms:invalidLayoutNodes', _('%s must be node indices, node names or a logical vector with one value per node.'), name);
    end
    return
  end
  if ischar(value)
    value = {value};
  end
  if isstring(value)
    value = cellstr(value);
  end
  if ~iscellstr(value) || isempty(nodeNames)
    error('Nelson:graph_algorithms:invalidLayoutNodes', _('%s must be node indices, node names or a logical vector with one value per node.'), name);
  end
  idx = zeros(numel(value), 1);
  for k = 1:numel(value)
    q = find(strcmp(value{k}, nodeNames), 1);
    if isempty(q)
      error('Nelson:graph_algorithms:unknownNode', _('Node ''%s'' not found.'), value{k});
    end
    idx(k) = q;
  end
end
%=============================================================================
function value = layoutChoice(value, choices, name)
  if ~(ischar(value) || (isstring(value) && isscalar(value)))
    error('Nelson:graph_algorithms:invalidLayoutChoice', _('%s must be one of: %s.'), name, strjoin(choices, ', '));
  end
  k = find(strcmpi(char(value), choices), 1);
  if isempty(k)
    error('Nelson:graph_algorithms:invalidLayoutChoice', _('%s must be one of: %s.'), name, strjoin(choices, ', '));
  end
  value = choices{k};
end
%=============================================================================
