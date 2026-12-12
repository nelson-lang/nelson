%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [ids, byName] = resolveNodes(G, nodeIDs, allowAll)
  % Internal: indices (column) of node identifiers; 'all' gives every node
  % when allowAll is true. byName is true when the nodes were given by name.
  N = numnodes(G);
  byName = nelson.graph_algorithms.internal.isNameQuery(nodeIDs);
  if allowAll && byName && (ischar(nodeIDs) || (isstring(nodeIDs) && isscalar(nodeIDs))) && strcmpi(char(nodeIDs), 'all')
    ids = (1:N)';
    byName = false;
    return
  end
  ids = nelson.graph_algorithms.internal.nodeIndex(G.NodeData, N, nodeIDs);
  ids = ids(:);
end
%=============================================================================
