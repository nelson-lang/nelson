%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [EndNodesData, EdgeData, NodeData, N] = addEdge(EndNodesData, EdgeData, NodeData, N, directed, varargin)
  % Internal: addedge(G, s, t), addedge(G, s, t, w), addedge(G, s, t, EdgeTable), addedge(G, EdgeTable)
  if numel(varargin) == 1 && istable(varargin{1})
    newTable = varargin{1};
    if isempty(newTable.Properties.VariableNames) || ~strcmp(newTable.Properties.VariableNames{1}, 'EndNodes')
      error('Nelson:graph_algorithms:invalidEdgeTable', _('The first variable of the edge table must be named EndNodes.'));
    end
    s = newTable.EndNodes(:, 1);
    t = newTable.EndNodes(:, 2);
    newData = newTable(:, 2:end);
    hasData = true;
  elseif numel(varargin) == 2 || numel(varargin) == 3
    s = varargin{1};
    t = varargin{2};
    newData = [];
    hasData = numel(varargin) == 3;
    if hasData
      third = varargin{3};
      if istable(third)
        newData = third;
      else
        if ~(isnumeric(third) && isreal(third))
          error('Nelson:graph_algorithms:invalidWeights', _('Weights must be a real double or single array.'));
        end
        newData = third;
      end
    end
  else
    error('Nelson:graph_algorithms:invalidSyntax', _('Wrong number of input arguments.'));
  end
  hasNames = istable(NodeData) && any(strcmp(NodeData.Properties.VariableNames, 'Name'));
  isName = nelson.graph_algorithms.internal.isNameQuery(s) || nelson.graph_algorithms.internal.isNameQuery(t);
  if isName
    if ~nelson.graph_algorithms.internal.isNameQuery(s) || ~nelson.graph_algorithms.internal.isNameQuery(t)
      error('Nelson:graph_algorithms:mixedEndNodes', _('Source and target nodes must both be numeric or both be node names.'));
    end
    sNames = cellstr(s);
    tNames = cellstr(t);
    [sNames, tNames] = expand(sNames(:), tNames(:));
    if hasNames
      known = NodeData.Name;
    else
      known = cell(0, 1);
    end
    % order of first appearance in s(1), t(1), s(2), t(2), ...
    candidates = [sNames'; tNames'];
    candidates = candidates(:);
    [~, first] = unique(candidates, 'first');
    candidates = candidates(sort(first));
    newNames = candidates(~ismember(candidates, known));
    if ~isempty(newNames) || ~hasNames
      [NodeData, N] = nelson.graph_algorithms.internal.addNode(NodeData, N, newNames);
      known = NodeData.Name;
    end
    [~, s] = ismember(sNames, known);
    [~, t] = ismember(tNames, known);
  else
    if ~(isnumeric(s) && isnumeric(t))
      error('Nelson:graph_algorithms:invalidEndNodeIds', _('Source and target nodes must be positive integers or node names.'));
    end
    s = double(s(:));
    t = double(t(:));
    [s, t] = expand(s, t);
    if any(s < 1 | s ~= fix(s)) || any(t < 1 | t ~= fix(t))
      error('Nelson:graph_algorithms:invalidEndNodeIds', _('Source and target nodes must be positive integers or node names.'));
    end
    maxNode = max([s; t; 0]);
    if maxNode > N
      [NodeData, N] = nelson.graph_algorithms.internal.addNode(NodeData, N, maxNode - N);
    end
  end
  m = numel(s);
  % data of the new edges, aligned with the existing edge variables
  oldVars = EdgeData.Properties.VariableNames;
  if ~hasData && isempty(oldVars)
    % no edge variable: only the number of rows changes
    [S, T] = nelson.graph_algorithms.internal.sort_edges([EndNodesData(:, 1); s], [EndNodesData(:, 2); t], directed);
    EndNodesData = [S, T];
    EdgeData = nelson.graph_algorithms.internal.emptyTable(numel(S));
    return
  end
  if ~hasData
    if any(strcmp(oldVars, 'Weight'))
      error('Nelson:graph_algorithms:missingWeights', ...
        _('Weights of the new edges are required: the graph has a Weight variable.'));
    end
    if ~isempty(oldVars)
      newData = defaultRows(EdgeData, m);
    else
      newData = nelson.graph_algorithms.internal.emptyTable(m);
    end
  elseif ~istable(newData)
    w = newData(:);
    if isscalar(w)
      w = repmat(w, m, 1);
    elseif numel(w) ~= m
      error('Nelson:graph_algorithms:invalidWeights', _('Weights must be a scalar or have one element per edge.'));
    end
    if size(EndNodesData, 1) > 0 && ~any(strcmp(oldVars, 'Weight'))
      error('Nelson:graph_algorithms:noWeights', _('Weights cannot be added: the graph has no Weight variable.'));
    end
    newData = table(w, 'VariableNames', {'Weight'});
    if ~isempty(oldVars)
      newData = mergeRows(EdgeData, newData, m);
    end
  else
    if height(newData) ~= m
      error('Nelson:graph_algorithms:invalidEdgeTable', _('The edge table must have one row per edge.'));
    end
    if ~isempty(oldVars)
      newVars = newData.Properties.VariableNames;
      if numel(newVars) ~= numel(oldVars) || ~all(ismember(newVars, oldVars))
        error('Nelson:graph_algorithms:unknownEdgeVariable', ...
          _('The new edges must have the same variables as the graph edges.'));
      end
      newData = newData(:, oldVars);
    end
  end
  if size(EndNodesData, 1) == 0 && isempty(oldVars)
    allData = newData;
  else
    allData = [EdgeData; newData];
  end
  S = [EndNodesData(:, 1); s];
  T = [EndNodesData(:, 2); t];
  [S, T, idx] = nelson.graph_algorithms.internal.sort_edges(S, T, directed);
  EndNodesData = [S, T];
  EdgeData = allData(idx, :);
end
%=============================================================================
function [s, t] = expand(s, t)
  if numel(s) == 1 && numel(t) > 1
    s = repmat(s, numel(t), 1);
  elseif numel(t) == 1 && numel(s) > 1
    t = repmat(t, numel(s), 1);
  end
  if numel(s) ~= numel(t)
    error('Nelson:graph_algorithms:endNodesSizeMismatch', _('Source and target node vectors must have the same number of elements.'));
  end
end
%=============================================================================
function R = defaultRows(model, m)
  % rows filled with default values (0 for numeric, '' for cell, false for logical...)
  names = model.Properties.VariableNames;
  if isempty(names)
    R = nelson.graph_algorithms.internal.emptyTable(m);
    return
  end
  cols = cell(1, numel(names));
  for k = 1:numel(names)
    cols{k} = defaultColumn(model.(names{k}), m);
  end
  R = table(cols{:}, 'VariableNames', names);
end
%=============================================================================
function c = defaultColumn(v, m)
  if iscell(v)
    c = repmat({[]}, m, size(v, 2));
  elseif isstring(v)
    c = repmat(string(missing), m, size(v, 2));
  elseif islogical(v)
    c = false(m, size(v, 2));
  elseif isnumeric(v)
    c = zeros(m, size(v, 2), class(v));
  else
    c = repmat(v(1, :), m, 1);
  end
end
%=============================================================================
function R = mergeRows(model, given, m)
  names = model.Properties.VariableNames;
  cols = cell(1, numel(names));
  for k = 1:numel(names)
    cols{k} = defaultColumn(model.(names{k}), m);
  end
  gnames = given.Properties.VariableNames;
  for k = 1:numel(gnames)
    pos = find(strcmp(names, gnames{k}));
    if isempty(pos)
      error('Nelson:graph_algorithms:unknownEdgeVariable', _('The new edges must have the same variables as the graph edges.'));
    end
    cols{pos} = given.(gnames{k});
  end
  R = table(cols{:}, 'VariableNames', names);
end
%=============================================================================
