%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function ids = nodeIndex(NodeData, N, nodeIDs)
  % Internal: resolve node identifiers (indices or names) to indices; error if unknown.
  ids = nelson.graph_algorithms.internal.findNode(NodeData, N, nodeIDs);
  if any(ids == 0)
    error('Nelson:graph_algorithms:unknownNode', _('Invalid node identifier.'));
  end
end
%=============================================================================
