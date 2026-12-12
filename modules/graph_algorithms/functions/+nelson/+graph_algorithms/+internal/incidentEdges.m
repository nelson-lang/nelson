%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [eid, nid] = incidentEdges(G, nodeID, mode, directed)
  % Internal: outedges / inedges, edges sorted by index.
  N = numnodes(G);
  id = nelson.graph_algorithms.internal.nodeIndex(G.NodeData, N, nodeID);
  if numel(id) ~= 1
    error('Nelson:graph_algorithms:invalidNodeID', _('A single node identifier is expected.'));
  end
  S = G.EndNodesData(:, 1);
  T = G.EndNodesData(:, 2);
  if ~directed
    eid = find(S == id | T == id);
    other = S(eid);
    other(S(eid) == id) = T(eid(S(eid) == id));
  elseif strcmp(mode, 'out')
    eid = find(S == id);
    other = T(eid);
  else
    eid = find(T == id);
    other = S(eid);
  end
  nid = other;
  if nelson.graph_algorithms.internal.isNameQuery(nodeID)
    nid = G.NodeData.Name(other);
  end
end
%=============================================================================
