%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function idx = graphPlotNodeIndex(nodeIDs, n, nodeNames)
  % Node indices (column) from indices, a logical vector or node names.
  if islogical(nodeIDs)
    if numel(nodeIDs) ~= n
      error('Nelson:graph_algorithms:invalidNodeIDs', _('Node IDs must be node indices, node names or a logical vector with one value per node.'));
    end
    idx = find(nodeIDs(:));
    return
  end
  if isnumeric(nodeIDs)
    idx = double(nodeIDs(:));
    if any(idx < 1 | idx > n | idx ~= fix(idx))
      error('Nelson:graph_algorithms:invalidNodeIDs', _('Node IDs must be node indices, node names or a logical vector with one value per node.'));
    end
    return
  end
  if ischar(nodeIDs)
    nodeIDs = {nodeIDs};
  end
  if isstring(nodeIDs)
    nodeIDs = cellstr(nodeIDs);
  end
  if ~iscellstr(nodeIDs)
    error('Nelson:graph_algorithms:invalidNodeIDs', _('Node IDs must be node indices, node names or a logical vector with one value per node.'));
  end
  idx = zeros(numel(nodeIDs), 1);
  for k = 1:numel(nodeIDs)
    q = [];
    if ~isempty(nodeNames)
      q = find(strcmp(nodeIDs{k}, nodeNames), 1);
    end
    if isempty(q)
      error('Nelson:graph_algorithms:unknownNode', _('Node ''%s'' not found.'), nodeIDs{k});
    end
    idx(k) = q;
  end
end
%=============================================================================
