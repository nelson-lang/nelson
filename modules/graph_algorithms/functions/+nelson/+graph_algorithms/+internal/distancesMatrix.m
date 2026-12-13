%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function d = distancesMatrix(G, directed, varargin)
  % Internal: distances(G, s, t, 'Method', m).
  args = varargin;
  sources = 'all';
  targets = 'all';
  if ~isempty(args) && ~nelson.graph_algorithms.internal.isOptionName(args{1}, {'Method'})
    sources = args{1};
    args(1) = [];
    if ~isempty(args) && ~nelson.graph_algorithms.internal.isOptionName(args{1}, {'Method'})
      targets = args{1};
      args(1) = [];
    end
  end
  opts = nelson.graph_algorithms.internal.nameValueOptions(args, struct('Method', 'auto'));
  [weights, method] = nelson.graph_algorithms.internal.pathMethod(G, directed, opts.Method, {'unweighted', ...
    'positive', 'mixed', 'acyclic'});
  if isempty(weights) && strcmp(method, 'acyclic')
    % without edge weights, the distances are the breadth-first ones
    method = 'unweighted';
  end
  src = nelson.graph_algorithms.internal.resolveNodes(G, sources, true);
  dst = nelson.graph_algorithms.internal.resolveNodes(G, targets, true);
  D = nelson.graph_algorithms.internal.shortestTree(G, directed, weights, method, src, false);
  d = D(:, dst);
end
%=============================================================================
