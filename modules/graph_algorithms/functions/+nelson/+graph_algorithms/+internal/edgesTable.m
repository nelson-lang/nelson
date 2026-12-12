%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function E = edgesTable(EndNodesData, EdgeData, NodeData)
  % Internal: build the public Edges table (EndNodes first).
  if ~isempty(NodeData) && any(strcmp(NodeData.Properties.VariableNames, 'Name'))
    names = NodeData.Name;
    if isempty(EndNodesData)
      endNodes = cell(0, 2);
    else
      endNodes = reshape(names(EndNodesData), size(EndNodesData));
    end
  else
    endNodes = EndNodesData;
  end
  E = table(endNodes, 'VariableNames', {'EndNodes'});
  if ~isempty(EdgeData) && width(EdgeData) > 0
    E = [E, EdgeData];
  end
end
%=============================================================================
