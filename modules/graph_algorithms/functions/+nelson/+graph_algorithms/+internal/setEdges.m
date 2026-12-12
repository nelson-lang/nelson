%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function EdgeData = setEdges(value, EndNodesData, NodeData)
  % Internal: validate a new Edges table and return its data without EndNodes.
  if ~istable(value)
    error('Nelson:graph_algorithms:invalidEdges', _('Edges must be a table.'));
  end
  M = size(EndNodesData, 1);
  if height(value) ~= M
    error('Nelson:graph_algorithms:edgesChangeCount', _('The number of edges cannot be changed by modifying the Edges table. Use addedge or rmedge.'));
  end
  names = value.Properties.VariableNames;
  if isempty(names) || ~strcmp(names{1}, 'EndNodes')
    error('Nelson:graph_algorithms:readOnlyEndNodes', _('The first variable of Edges must be EndNodes.'));
  end
  current = nelson.graph_algorithms.internal.edgesTable(EndNodesData, [], NodeData);
  if ~isequal(value.EndNodes, current.EndNodes)
    error('Nelson:graph_algorithms:readOnlyEndNodes', _('EndNodes cannot be modified. Use addedge, rmedge or flipedge.'));
  end
  EdgeData = value(:, 2:end);
  if any(strcmp(EdgeData.Properties.VariableNames, 'Weight'))
    w = EdgeData.Weight;
    if ~(isnumeric(w) && isreal(w) && (iscolumn(w) || isempty(w)))
      error('Nelson:graph_algorithms:invalidWeights', _('Weight must be a real numeric column vector.'));
    end
  end
end
%=============================================================================
