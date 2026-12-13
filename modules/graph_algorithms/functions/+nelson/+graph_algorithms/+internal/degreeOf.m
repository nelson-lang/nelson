%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function d = degreeOf(d, NodeData, N, nodeIDs)
  % Internal: degrees d of the nodes nodeIDs, with the shape of nodeIDs.
  ids = nelson.graph_algorithms.internal.nodeIndex(NodeData, N, nodeIDs);
  d = d(ids);
  if ~ischar(nodeIDs)
    d = reshape(d, size(nodeIDs));
  end
end
%=============================================================================
