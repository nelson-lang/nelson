%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [n, endNodes, nodeNames] = graphPlotCheck(H)
  % Checks that H is one GraphPlot and returns its node count, edges and node names.
  if ~(isscalar(H) && isgraphics(H, 'graphplot'))
    error('Nelson:graph_algorithms:invalidGraphPlot', _('First argument must be a GraphPlot object.'));
  end
  n = numel(get(H, 'XData'));
  endNodes = get(H, 'EdgeEndNodes');
  nodeNames = {};
  labels = get(H, 'NodeLabelAuto');
  % node names are the automatic labels when they are not the node indices
  if iscell(labels) && numel(labels) == n
    numbers = arrayfun(@(k) sprintf('%d', k), 1:n, 'UniformOutput', false);
    if ~isequal(reshape(labels, 1, []), numbers)
      nodeNames = reshape(labels, 1, []);
    end
  end
end
%=============================================================================
