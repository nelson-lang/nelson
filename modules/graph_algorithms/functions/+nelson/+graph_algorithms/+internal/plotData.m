%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [weights, nodeNames] = plotData(G)
  % Edge weights (empty when there is no numeric Weight variable) and node names
  % (empty cell when the nodes have no Name variable) of a graph or digraph.
  weights = [];
  edgeData = G.EdgeData;
  if istable(edgeData) && any(strcmp(edgeData.Properties.VariableNames, 'Weight'))
    w = edgeData.Weight;
    if isnumeric(w) && isreal(w) && size(w, 2) == 1
      weights = double(w);
    end
  end
  nodeNames = {};
  nodeData = G.NodeData;
  if istable(nodeData) && any(strcmp(nodeData.Properties.VariableNames, 'Name'))
    nodeNames = cellstr(nodeData.Name);
  end
end
%=============================================================================
