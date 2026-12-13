%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [S, T, EdgeData, NodeData, N] = construct(directed, varargin)
  % Internal: parse every graph/digraph constructor syntax.
  % Returns 1-based end nodes S, T (column vectors, canonical order), the edge
  % table without EndNodes, the node table and the number of nodes.
  [args, omitSelfLoops, type] = trailingOptions(varargin);
  EdgeData = [];
  NodeData = [];
  nbNodes = [];
  weights = [];
  hasWeights = false;
  if ~isempty(type) && (isempty(args) || ~isAdjacencyForm(args))
    error('Nelson:graph_algorithms:invalidSyntax', _('The upper and lower options require an adjacency matrix.'));
  end
  if isempty(args)
    s = zeros(0, 1);
    t = zeros(0, 1);
    nbNodes = 0;
  elseif istable(args{1})
    % graph(EdgeTable) / graph(EdgeTable, NodeTable)
    if numel(args) > 2
      error('Nelson:graph_algorithms:invalidSyntax', _('Too many input arguments.'));
    end
    edgeTable = args{1};
    names = edgeTable.Properties.VariableNames;
    if isempty(names) || ~strcmp(names{1}, 'EndNodes')
      error('Nelson:graph_algorithms:invalidEdgeTable', _('The first variable of the edge table must be named EndNodes.'));
    end
    endNodes = edgeTable.EndNodes;
    if size(endNodes, 2) ~= 2
      error('Nelson:graph_algorithms:invalidEdgeTable', _('EndNodes must have two columns.'));
    end
    s = endNodes(:, 1);
    t = endNodes(:, 2);
    EdgeData = edgeTable(:, 2:end);
    if numel(args) == 2
      [NodeData, nbNodes] = nodeTableFromArgument(args{2});
    end
  elseif isAdjacencyForm(args)
    [s, t, weights, hasWeights, NodeData, nbNodes] = fromAdjacency(args, type, directed);
  else
    % graph(s, t, ...)
    if numel(args) < 2
      error('Nelson:graph_algorithms:invalidSyntax', _('Not enough input arguments.'));
    end
    if numel(args) > 4
      error('Nelson:graph_algorithms:invalidSyntax', _('Too many input arguments.'));
    end
    s = args{1};
    t = args{2};
    if numel(args) >= 3
      third = args{3};
      if istable(third)
        EdgeData = third;
      elseif ~isempty(third) || ~isnumeric(third)
        weights = checkWeights(third);
        hasWeights = true;
      end
    end
    if numel(args) == 4
      fourth = args{4};
      if isnumeric(fourth) && isscalar(fourth)
        if ~isreal(fourth) || fourth < 0 || fourth ~= fix(fourth) || ~isfinite(fourth)
          error('Nelson:graph_algorithms:invalidNumNodes', _('Number of nodes must be a nonnegative integer scalar.'));
        end
        nbNodes = double(fourth);
      else
        [NodeData, nbNodes] = nodeTableFromArgument(fourth);
      end
    end
  end
  % node names given as end nodes
  [s, t, NodeData, nbNodes] = resolveEndNodes(s, t, NodeData, nbNodes);
  M = numel(s);
  if hasWeights
    if isscalar(weights)
      weights = repmat(weights, M, 1);
    elseif numel(weights) ~= M
      error('Nelson:graph_algorithms:invalidWeights', _('Weights must be a scalar or have one element per edge.'));
    end
    weights = weights(:);
  end
  if istable(EdgeData)
    if height(EdgeData) ~= M
      error('Nelson:graph_algorithms:invalidEdgeTable', _('The edge table must have one row per edge.'));
    end
    checkWeightVariable(EdgeData);
  end
  if omitSelfLoops
    keep = (s ~= t);
    s = s(keep);
    t = t(keep);
    if hasWeights
      weights = weights(keep);
    end
    if istable(EdgeData)
      EdgeData = EdgeData(keep, :);
    end
    M = numel(s);
  end
  [S, T, idx] = nelson.graph_algorithms.internal.sort_edges(s, t, directed);
  if ~istable(EdgeData)
    if hasWeights
      EdgeData = table(weights(idx), 'VariableNames', {'Weight'});
    else
      EdgeData = nelson.graph_algorithms.internal.emptyTable(M);
    end
  else
    EdgeData = EdgeData(idx, :);
  end
  N = nbNodes;
  if ~istable(NodeData)
    NodeData = nelson.graph_algorithms.internal.emptyTable(N);
  end
end
%=============================================================================
function [args, omitSelfLoops, type] = trailingOptions(args)
  % 'omitselfloops' and 'upper' / 'lower' close the argument list, in any order
  omitSelfLoops = false;
  type = '';
  while numel(args) > 1 && isOption(args{end})
    option = lower(char(args{end}));
    if strcmp(option, 'omitselfloops')
      if omitSelfLoops
        error('Nelson:graph_algorithms:invalidSyntax', _('Option omitselfloops is given more than once.'));
      end
      omitSelfLoops = true;
    else
      if ~isempty(type)
        error('Nelson:graph_algorithms:invalidSyntax', _('Only one of the upper and lower options can be given.'));
      end
      type = option;
    end
    args(end) = [];
  end
end
%=============================================================================
function tf = isOption(value)
  tf = (ischar(value) && isrow(value)) || (isstring(value) && isscalar(value));
  if tf
    tf = any(strcmpi(char(value), {'omitselfloops', 'upper', 'lower'}));
  end
end
%=============================================================================
function tf = isAdjacencyForm(args)
  first = args{1};
  tf = false;
  if ~(isnumeric(first) || islogical(first)) || ndims(first) ~= 2 || size(first, 1) ~= size(first, 2)
    return
  end
  if numel(args) == 1
    tf = true;
    return
  end
  second = args{2};
  if isnumeric(second) || islogical(second)
    % graph(s, t) with numeric end nodes
    tf = false;
    return
  end
  tf = true;
end
%=============================================================================
function [s, t, weights, hasWeights, NodeData, nbNodes] = fromAdjacency(args, type, directed)
  A = args{1};
  rest = args(2:end);
  if ~isempty(type) && directed
    error('Nelson:graph_algorithms:invalidSyntax', _('The upper and lower options are only valid for graph.'));
  end
  if numel(rest) > 1
    if isOption(rest{end})
      error('Nelson:graph_algorithms:invalidSyntax', _('Options must come after the node names.'));
    end
    error('Nelson:graph_algorithms:invalidSyntax', _('Too many input arguments.'));
  end
  if ~(isa(A, 'double') || isa(A, 'single') || islogical(A))
    error('Nelson:graph_algorithms:invalidAdjacency', _('Adjacency matrix type must be double, single or logical.'));
  end
  if ~isreal(A)
    error('Nelson:graph_algorithms:invalidAdjacency', _('Adjacency matrix must be real.'));
  end
  if ~directed
    switch type
      case 'upper'
        A = triu(A);
      case 'lower'
        A = tril(A).';
      otherwise
        if ~isequal(A, A.')
          error('Nelson:graph_algorithms:asymmetricAdjacency', _('Adjacency matrix must be symmetric.'));
        end
        A = triu(A);
    end
  end
  [i, j, v] = find(A);
  s = i(:);
  t = j(:);
  hasWeights = ~islogical(A);
  if ~hasWeights
    weights = [];
  else
    if isa(A, 'single')
      weights = single(full(v(:)));
    else
      weights = double(full(v(:)));
    end
    if isempty(weights)
      weights = zeros(0, 1);
    end
  end
  nbNodes = size(A, 1);
  NodeData = [];
  if numel(rest) == 1
    [NodeData, n2] = nodeTableFromArgument(rest{1});
    if n2 ~= nbNodes
      error('Nelson:graph_algorithms:invalidNodeNames', _('The number of node names must match the size of the adjacency matrix.'));
    end
  end
end
%=============================================================================
function w = checkWeights(w)
  if ~(isnumeric(w) && isreal(w) && (isa(w, 'double') || isa(w, 'single'))) || issparse(w)
    error('Nelson:graph_algorithms:invalidWeights', _('Weights must be a real double or single array.'));
  end
  if isempty(w)
    w = zeros(0, 1, class(w));
  end
end
%=============================================================================
function checkWeightVariable(EdgeData)
  if any(strcmp(EdgeData.Properties.VariableNames, 'Weight'))
    w = EdgeData.Weight;
    if ~(isnumeric(w) && isreal(w) && iscolumn(w)) && ~isempty(w)
      error('Nelson:graph_algorithms:invalidWeights', _('Weight must be a real numeric column vector.'));
    end
  end
end
%=============================================================================
function [NodeData, nbNodes] = nodeTableFromArgument(value)
  if istable(value)
    NodeData = value;
    nbNodes = height(value);
    if any(strcmp(value.Properties.VariableNames, 'Name'))
      NodeData.Name = nelson.graph_algorithms.internal.checkNames(value.Name);
    end
  else
    names = nelson.graph_algorithms.internal.checkNames(value);
    nbNodes = numel(names);
    NodeData = table(names, 'VariableNames', {'Name'});
  end
end
%=============================================================================
function [s, t, NodeData, nbNodes] = resolveEndNodes(s, t, NodeData, nbNodes)
  sIsName = iscellstr(s) || isstring(s) || ischar(s) || iscategorical(s);
  tIsName = iscellstr(t) || isstring(t) || ischar(t) || iscategorical(t);
  if sIsName ~= tIsName
    error('Nelson:graph_algorithms:mixedEndNodes', _('Source and target nodes must both be numeric or both be node names.'));
  end
  if sIsName
    categoriesNames = {};
    if iscategorical(s)
      categoriesNames = [categoriesNames; categories(s)];
    end
    if iscategorical(t)
      categoriesNames = [categoriesNames; categories(t)];
    end
    s = toCellNames(s);
    t = toCellNames(t);
    [s, t] = expandScalar(s, t);
    if istable(NodeData) && any(strcmp(NodeData.Properties.VariableNames, 'Name'))
      known = NodeData.Name;
    else
      if istable(NodeData)
        error('Nelson:graph_algorithms:invalidNodeNames', _('Node table must have a Name variable when end nodes are names.'));
      end
      % order of first appearance in s(1), t(1), s(2), t(2), ...
      pairs = [reshape(s, 1, []); reshape(t, 1, [])];
      allNames = [categoriesNames(:); pairs(:)];
      [~, first] = unique(allNames, 'first');
      known = allNames(sort(first));
      known = nelson.graph_algorithms.internal.checkNames(reshape(known, [], 1));
      NodeData = table(known, 'VariableNames', {'Name'});
      nbNodes = numel(known);
    end
    [okS, s] = ismember(s(:), known);
    [okT, t] = ismember(t(:), known);
    if ~all(okS) || ~all(okT)
      error('Nelson:graph_algorithms:unknownNodeName', _('Node names must be names of nodes in the graph.'));
    end
    s = double(s);
    t = double(t);
  else
    if ~(isnumeric(s) && isnumeric(t)) || ~isreal(s) || ~isreal(t)
      error('Nelson:graph_algorithms:invalidEndNodeIds', _('Source and target nodes must be positive integers or node names.'));
    end
    s = double(full(s(:)));
    t = double(full(t(:)));
    [s, t] = expandScalar(s, t);
    if any(s < 1 | s ~= fix(s) | ~isfinite(s)) || any(t < 1 | t ~= fix(t) | ~isfinite(t))
      error('Nelson:graph_algorithms:invalidEndNodeIds', _('Source and target nodes must be positive integers or node names.'));
    end
    maxNode = max([s; t; 0]);
    if isempty(nbNodes)
      nbNodes = maxNode;
    elseif maxNode > nbNodes
      error('Nelson:graph_algorithms:nodeOutOfRange', _('Node indices must not exceed the number of nodes.'));
    end
  end
end
%=============================================================================
function c = toCellNames(v)
  if iscategorical(v)
    c = cellstr(v);
  elseif ischar(v)
    c = {v};
  else
    c = cellstr(v);
  end
  c = c(:);
end
%=============================================================================
function [s, t] = expandScalar(s, t)
  if numel(s) == 1 && numel(t) > 1
    s = repmat(s, numel(t), 1);
  elseif numel(t) == 1 && numel(s) > 1
    t = repmat(t, numel(s), 1);
  end
  if numel(s) ~= numel(t)
    error('Nelson:graph_algorithms:endNodesSizeMismatch', _('Source and target node vectors must have the same number of elements.'));
  end
  s = s(:);
  t = t(:);
end
%=============================================================================
