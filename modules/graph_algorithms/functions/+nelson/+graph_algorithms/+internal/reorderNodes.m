%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [H, idx] = reorderNodes(G, order, directed)
  % Internal: H has the nodes of G in the order given; idx maps edges of H to edges of G.
  N = numnodes(G);
  p = nelson.graph_algorithms.internal.nodeIndex(G.NodeData, N, order);
  if numel(p) ~= N || ~isequal(sort(p(:)).', 1:N)
    error('Nelson:graph_algorithms:invalidPermutation', _('Order must be a permutation of the nodes.'));
  end
  inv = zeros(N, 1);
  inv(p) = 1:N;
  S = inv(G.EndNodesData(:, 1));
  T = inv(G.EndNodesData(:, 2));
  [S, T, idx] = nelson.graph_algorithms.internal.sort_edges(S, T, directed);
  H = G;
  H.EndNodesData = [S, T];
  H.EdgeData = G.EdgeData(idx, :);
  H.NodeData = G.NodeData(p, :);
end
%=============================================================================
