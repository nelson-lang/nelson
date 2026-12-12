%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function NodeData = setNodes(value, N)
  % Internal: validate a new Nodes table.
  if ~istable(value)
    error('Nelson:graph_algorithms:invalidNodes', _('Nodes must be a table.'));
  end
  if height(value) ~= N
    error('Nelson:graph_algorithms:nodesChangeCount', _('The number of nodes cannot be changed by modifying the Nodes table. Use addnode or rmnode.'));
  end
  NodeData = value;
  if any(strcmp(value.Properties.VariableNames, 'Name'))
    NodeData.Name = nelson.graph_algorithms.internal.checkNames(value.Name);
  end
end
%=============================================================================
