%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function H = subgraph(G, nodeIDs, directed)
  % Internal: subgraph induced by nodeIDs, nodes kept in the order of G.
  N = numnodes(G);
  if islogical(nodeIDs)
    if numel(nodeIDs) ~= N
      error('Nelson:graph_algorithms:invalidNodeID', _('Logical node selection must have one element per node.'));
    end
    nodeIDs = find(nodeIDs);
  end
  ids = nelson.graph_algorithms.internal.nodeIndex(G.NodeData, N, nodeIDs);
  if numel(unique(ids)) ~= numel(ids)
    error('Nelson:graph_algorithms:duplicateNodes', _('Node identifiers must be unique.'));
  end
  ids = ids(:);
  newIndex = zeros(N, 1);
  newIndex(ids) = 1:numel(ids);
  S = G.EndNodesData(:, 1);
  T = G.EndNodesData(:, 2);
  keep = newIndex(S) > 0 & newIndex(T) > 0;
  [S2, T2, idx] = nelson.graph_algorithms.internal.sort_edges(newIndex(S(keep)), newIndex(T(keep)), directed);
  H = G;
  H.EndNodesData = [S2, T2];
  kept = find(keep);
  H.EdgeData = G.EdgeData(kept(idx), :);
  H.NodeData = G.NodeData(ids, :);
  H.NodeCount = numel(ids);
end
%=============================================================================
