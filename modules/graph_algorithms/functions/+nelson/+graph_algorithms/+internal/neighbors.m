%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function nodeIDs = neighbors(G, nodeID, mode, directed)
  % Internal: successors, predecessors or neighbors of one node.
  N = numnodes(G);
  id = nelson.graph_algorithms.internal.nodeIndex(G.NodeData, N, nodeID);
  if numel(id) ~= 1
    error('Nelson:graph_algorithms:invalidNodeID', _('A single node identifier is expected.'));
  end
  if ~directed
    mode = 'successors';
  end
  nodeIDs = nelson.graph_algorithms.internal.query(mode, N, G.EndNodesData(:, 1), G.EndNodesData(:, 2), directed, id);
  if nelson.graph_algorithms.internal.isNameQuery(nodeID)
    nodeIDs = G.NodeData.Name(nodeIDs);
  end
end
%=============================================================================
