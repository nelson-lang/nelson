%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [H, eind, ecount] = simplify(G, directed, varargin)
  % Internal: simplify(G, method, selfLoopFlag, Name, Value)
  %   method: 'first', 'last', 'min', 'max' (pick one edge) or 'sum', 'mean' (aggregate)
  %   'PickVariable' (min, max) and 'AggregationVariables' (sum, mean)
  [method, keepSelfLoops, pickVariable, aggregationVariables] = parseOptions(varargin);
  edgeVars = G.EdgeData.Properties.VariableNames;
  S = G.EndNodesData(:, 1);
  T = G.EndNodesData(:, 2);
  M = numel(S);
  % edges are sorted, so parallel edges are consecutive
  if M == 0
    groupId = zeros(0, 1);
  else
    newGroup = [true; (S(2:end) ~= S(1:end-1)) | (T(2:end) ~= T(1:end-1))];
    groupId = cumsum(newGroup);
  end
  nbGroups = max([groupId; 0]);
  ecountAll = accumarray(groupId, 1, [nbGroups, 1]);
  firstOfGroup = zeros(nbGroups, 1);
  if M > 0
    firstOfGroup = find(newGroup);
  end
  switch method
    case {'min', 'max'}
      if isempty(pickVariable)
        if ~any(strcmp(edgeVars, 'Weight'))
          error('Nelson:graph_algorithms:noWeights', ...
            _('The graph has no Weight variable: give the PickVariable option.'));
        end
        pickVariable = 'Weight';
      end
      pickName = edgeVariableNames(pickVariable, edgeVars, 'PickVariable');
      if numel(pickName) ~= 1
        error('Nelson:graph_algorithms:invalidOption', _('PickVariable must name a single edge variable.'));
      end
      values = G.EdgeData.(pickName{1});
      if size(values, 2) ~= 1
        error('Nelson:graph_algorithms:invalidOption', _('PickVariable must be an edge variable with one column.'));
      end
      pick = zeros(nbGroups, 1);
      for g = 1:nbGroups
        members = firstOfGroup(g):(firstOfGroup(g) + ecountAll(g) - 1);
        if strcmp(method, 'min')
          [~, k] = min(values(members));
        else
          [~, k] = max(values(members));
        end
        pick(g) = members(k);
      end
      data = G.EdgeData(pick, :);
    case {'sum', 'mean'}
      if isnumeric(aggregationVariables) && isempty(aggregationVariables)
        if ~any(strcmp(edgeVars, 'Weight'))
          error('Nelson:graph_algorithms:noWeights', ...
            _('The graph has no Weight variable: give the AggregationVariables option.'));
        end
        aggregationVariables = 'Weight';
      end
      names = edgeVariableNames(aggregationVariables, edgeVars, 'AggregationVariables');
      names = edgeVars(ismember(edgeVars, names));
      pick = firstOfGroup;
      cols = cell(1, numel(names));
      for j = 1:numel(names)
        v = G.EdgeData.(names{j});
        if ~(isnumeric(v) || islogical(v))
          error('Nelson:graph_algorithms:invalidOption', ...
            _('AggregationVariables must be numeric or logical edge variables.'));
        end
        v = double(v);
        agg = zeros(nbGroups, size(v, 2));
        for c = 1:size(v, 2)
          agg(:, c) = accumarray(groupId, v(:, c), [nbGroups, 1]);
        end
        if strcmp(method, 'mean')
          agg = agg ./ ecountAll;
        end
        cols{j} = agg;
      end
      if isempty(names)
        data = nelson.graph_algorithms.internal.emptyTable(nbGroups);
      else
        data = table(cols{:}, 'VariableNames', names);
      end
    case 'last'
      pick = firstOfGroup + ecountAll - 1;
      data = G.EdgeData(pick, :);
    otherwise
      pick = firstOfGroup;
      data = G.EdgeData(pick, :);
  end
  keepGroup = true(nbGroups, 1);
  if ~keepSelfLoops
    keepGroup = S(pick) ~= T(pick);
  end
  H = G;
  H.EndNodesData = [S(pick(keepGroup)), T(pick(keepGroup))];
  H.EdgeData = data(keepGroup, :);
  groupMap = zeros(nbGroups, 1);
  groupMap(keepGroup) = 1:sum(keepGroup);
  eind = zeros(M, 1);
  if M > 0
    eind = groupMap(groupId);
  end
  ecount = ecountAll(keepGroup);
end
%=============================================================================
function [method, keepSelfLoops, pickVariable, aggregationVariables] = parseOptions(args)
  method = 'first';
  keepSelfLoops = false;
  pickVariable = [];
  aggregationVariables = [];
  pos = 1;
  methodNames = {'first', 'last', 'min', 'max', 'sum', 'mean'};
  if pos <= numel(args) && isText(args{pos}) && any(strcmpi(char(args{pos}), methodNames))
    method = lower(char(args{pos}));
    pos = pos + 1;
  end
  if pos <= numel(args) && isText(args{pos}) && any(strcmpi(char(args{pos}), {'omitselfloops', 'keepselfloops'}))
    keepSelfLoops = strcmpi(char(args{pos}), 'keepselfloops');
    pos = pos + 1;
  end
  hasPick = false;
  hasAggregation = false;
  while pos <= numel(args)
    if pos == numel(args) || ~isText(args{pos})
      error('Nelson:graph_algorithms:invalidOption', _('Invalid simplify option.'));
    end
    switch lower(char(args{pos}))
      case 'pickvariable'
        pickVariable = args{pos + 1};
        hasPick = true;
      case 'aggregationvariables'
        aggregationVariables = args{pos + 1};
        hasAggregation = true;
      otherwise
        error('Nelson:graph_algorithms:invalidOption', _('Invalid simplify option.'));
    end
    pos = pos + 2;
  end
  if hasPick && ~any(strcmp(method, {'min', 'max'}))
    error('Nelson:graph_algorithms:invalidOption', _('PickVariable is only valid with the min and max methods.'));
  end
  if hasAggregation && ~any(strcmp(method, {'sum', 'mean'}))
    error('Nelson:graph_algorithms:invalidOption', ...
      _('AggregationVariables is only valid with the sum and mean methods.'));
  end
  if hasAggregation && isempty(aggregationVariables) && (iscell(aggregationVariables) || isstring(aggregationVariables))
    % {} : no aggregated variable
    aggregationVariables = cell(1, 0);
  end
end
%=============================================================================
function tf = isText(value)
  tf = (ischar(value) && (isrow(value) || isempty(value))) || (isstring(value) && isscalar(value));
end
%=============================================================================
function names = edgeVariableNames(value, edgeVars, optionName)
  % variable names given by name(s) or by index in the Edges table (EndNodes is 1)
  if isnumeric(value) && ~isempty(value)
    if ~isreal(value) || any(value(:) ~= fix(value(:))) || any(value(:) < 2) || any(value(:) > numel(edgeVars) + 1)
      error('Nelson:graph_algorithms:invalidOption', ...
        _('%s must give edge variables by name or by index from 2 to the number of Edges variables.'), optionName);
    end
    names = edgeVars(value(:) - 1);
    return
  end
  if ischar(value)
    names = {value};
  elseif isstring(value) || iscellstr(value)
    names = cellstr(value);
  else
    error('Nelson:graph_algorithms:invalidOption', ...
      _('%s must give edge variables by name or by index from 2 to the number of Edges variables.'), optionName);
  end
  names = reshape(names, 1, []);
  if ~all(ismember(names, edgeVars))
    error('Nelson:graph_algorithms:invalidOption', ...
      _('%s must give edge variables by name or by index from 2 to the number of Edges variables.'), optionName);
  end
end
%=============================================================================
