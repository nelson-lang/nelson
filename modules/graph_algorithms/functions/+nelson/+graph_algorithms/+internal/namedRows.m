%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function rows = namedRows(G, rows, asString)
  % Internal: each row of node indices replaced by the node names, when the
  % nodes have names.
  if ~any(strcmp(G.Nodes.Properties.VariableNames, 'Name'))
    return
  end
  for k = 1:numel(rows)
    rows{k} = nelson.graph_algorithms.internal.nodeNamesOf(G, rows{k}, asString);
  end
end
%=============================================================================
