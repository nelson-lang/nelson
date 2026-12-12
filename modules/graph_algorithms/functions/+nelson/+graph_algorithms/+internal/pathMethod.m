%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [weights, method] = pathMethod(G, directed, method, allowed)
  % Internal: edge weights and the resolved shortest path method.
  % allowed lists the methods accepted besides 'auto'.
  method = nelson.graph_algorithms.internal.optionChoice(method, 'Method', [{'auto'}, allowed]);
  [weights, ~] = nelson.graph_algorithms.internal.plotData(G);
  if ~directed && any(strcmp(method, {'mixed', 'acyclic'}))
    error('Nelson:graph_algorithms:directedMethod', _('Method ''%s'' requires a directed graph.'), method);
  end
  if strcmp(method, 'auto')
    if isempty(weights)
      method = 'unweighted';
    elseif all(weights >= 0)
      method = 'positive';
    elseif directed
      method = 'mixed';
    end
  end
  if strcmp(method, 'unweighted')
    weights = [];
    return
  end
  if ~directed && any(weights < 0)
    error('Nelson:graph_algorithms:negativeUndirected', _('Undirected graphs with negative edge weights are not supported: each negative edge is a negative cycle.'));
  end
end
%=============================================================================
