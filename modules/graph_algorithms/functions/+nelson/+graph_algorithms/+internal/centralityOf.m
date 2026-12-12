%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function C = centralityOf(G, directed, type, varargin)
  % Internal: centrality(G, type, Name, Value).
  if directed
    types = {'indegree', 'outdegree', 'incloseness', 'outcloseness', 'betweenness', 'pagerank', 'hubs', 'authorities'};
  else
    types = {'degree', 'closeness', 'betweenness', 'pagerank', 'eigenvector'};
  end
  type = nelson.graph_algorithms.internal.optionChoice(type, 'type', types);
  defaults = struct('Cost', [], 'Importance', [], 'FollowProbability', 0.85, 'Tolerance', 1e-4, 'MaxIterations', 100);
  opts = nelson.graph_algorithms.internal.nameValueOptions(varargin, defaults);
  EN = G.EndNodesData;
  N = numnodes(G);
  M = size(EN, 1);
  usesCost = any(strcmp(type, {'closeness', 'incloseness', 'outcloseness', 'betweenness'}));
  if usesCost && ~isempty(opts.Importance)
    error('Nelson:graph_algorithms:centralityOption', _('The ''Importance'' option is not valid for this centrality type.'));
  end
  if ~usesCost && ~isempty(opts.Cost)
    error('Nelson:graph_algorithms:centralityOption', _('The ''Cost'' option is not valid for this centrality type.'));
  end
  if usesCost
    cost = edgeValues(opts.Cost, M, 'Cost');
    if strcmp(type, 'betweenness') && any(cost <= 0)
      error('Nelson:graph_algorithms:invalidCost', _('''Cost'' values must be positive.'));
    end
    switch type
      case 'betweenness'
        C = nelson.graph_algorithms.internal.structure('betweenness', N, EN(:, 1), EN(:, 2), directed, cost);
      case 'incloseness'
        C = nelson.graph_algorithms.internal.structure('closeness', N, EN(:, 1), EN(:, 2), directed, cost, true);
      otherwise
        C = nelson.graph_algorithms.internal.structure('closeness', N, EN(:, 1), EN(:, 2), directed, cost, false);
    end
    C = reshape(C, [], 1);
    return
  end
  w = edgeValues(opts.Importance, M, 'Importance');
  if isempty(w)
    w = ones(M, 1);
  end
  switch type
    case 'degree'
      C = accumarray(EN(:, 1), w, [N, 1]) + accumarray(EN(:, 2), w, [N, 1]);
    case 'indegree'
      C = accumarray(EN(:, 2), w, [N, 1]);
    case 'outdegree'
      C = accumarray(EN(:, 1), w, [N, 1]);
    otherwise
      d = opts.FollowProbability;
      if ~(isnumeric(d) && isreal(d) && isscalar(d)) || d < 0 || d > 1
        error('Nelson:graph_algorithms:invalidFollowProbability', _('''FollowProbability'' must be a scalar between 0 and 1.'));
      end
      C = nelson.graph_algorithms.internal.structure(type, N, EN(:, 1), EN(:, 2), directed, w, double(d), double(opts.Tolerance), double(opts.MaxIterations));
      C = reshape(C, [], 1);
  end
end
%=============================================================================
function v = edgeValues(value, M, name)
  v = [];
  if isempty(value)
    return
  end
  if ~(isnumeric(value) && isreal(value)) || numel(value) ~= M || any(~isfinite(value(:))) || any(value(:) < 0)
    error('Nelson:graph_algorithms:invalidEdgeValues', _('''%s'' must be a vector of nonnegative values, one per edge.'), name);
  end
  v = double(full(reshape(value, [], 1)));
end
%=============================================================================
