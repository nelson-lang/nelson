%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function layout(H, varargin)
  % layout(H), layout(H, method), layout(H, method, Name, Value): new node positions of a GraphPlot.
  [n, endNodes, nodeNames] = nelson.graph_algorithms.internal.graphPlotCheck(H);
  method = 'auto';
  opts = varargin;
  if ~isempty(opts)
    method = opts{1};
    opts = opts(2:end);
  end
  directed = strcmp(char(get(H, 'GraphDirected')), 'on');
  weights = get(H, 'EdgeWeights');
  [x, y, z, edgeCoords] = nelson.graph_algorithms.internal.layoutCoords(n, endNodes, directed, weights, nodeNames, method, opts{:});
  is3d = ~isempty(z);
  if ~is3d
    % 2-D layouts have a zero ZData
    z = zeros(n, 1);
  end
  set(H, 'XData', reshape(x, 1, []), 'YData', reshape(y, 1, []), 'ZData', reshape(z, 1, []), 'EdgeCoordinates', edgeCoords);
  ax = ancestor(H, 'axes');
  if ~isempty(ax)
    if ~is3d
      view(ax, 2);
    else
      view(ax, 3);
    end
  end
end
%=============================================================================
