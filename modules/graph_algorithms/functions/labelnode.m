%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function labelnode(H, nodeIDs, labels)
  % labelnode(H, nodeIDs, labels): labels of some nodes of a GraphPlot.
  narginchk(3, 3);
  [n, ~, nodeNames] = nelson.graph_algorithms.internal.graphPlotCheck(H);
  idx = nelson.graph_algorithms.internal.graphPlotNodeIndex(nodeIDs, n, nodeNames);
  labels = nelson.graph_algorithms.internal.graphPlotLabels(labels, numel(idx));
  current = get(H, 'NodeLabel');
  if numel(current) ~= n
    current = repmat({''}, 1, n);
  end
  current(idx) = labels;
  set(H, 'NodeLabel', current);
end
%=============================================================================
