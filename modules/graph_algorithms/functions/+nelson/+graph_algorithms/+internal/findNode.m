%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function ids = findNode(NodeData, N, nodeIDs)
  % Internal: node indices of nodeIDs (0 when the node does not exist).
  if isnumeric(nodeIDs)
    if ~isreal(nodeIDs) || any(nodeIDs(:) ~= fix(nodeIDs(:))) || any(nodeIDs(:) < 1)
      error('Nelson:graph_algorithms:invalidNodeID', _('Node indices must be positive integers.'));
    end
    ids = double(nodeIDs(:));
    ids(ids > N) = 0;
    return
  end
  if iscategorical(nodeIDs)
    nodeIDs = cellstr(nodeIDs);
  elseif ischar(nodeIDs)
    nodeIDs = {nodeIDs};
  elseif isstring(nodeIDs)
    nodeIDs = cellstr(nodeIDs);
  end
  if ~iscellstr(nodeIDs)
    error('Nelson:graph_algorithms:invalidNodeID', _('Node identifiers must be node indices or node names.'));
  end
  if ~(istable(NodeData) && any(strcmp(NodeData.Properties.VariableNames, 'Name')))
    error('Nelson:graph_algorithms:noNodeNames', _('Node names cannot be used: the graph nodes have no names.'));
  end
  [~, loc] = ismember(nodeIDs(:), NodeData.Name);
  ids = double(loc(:));
end
%=============================================================================
