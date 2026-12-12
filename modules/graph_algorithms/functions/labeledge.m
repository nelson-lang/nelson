%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function labeledge(H, varargin)
  % labeledge(H, s, t, labels), labeledge(H, idx, labels): labels of some edges of a GraphPlot.
  narginchk(3, 4);
  [n, endNodes, nodeNames] = nelson.graph_algorithms.internal.graphPlotCheck(H);
  m = size(endNodes, 1);
  directed = strcmp(char(get(H, 'GraphDirected')), 'on');
  if nargin == 3
    idx = nelson.graph_algorithms.internal.graphPlotEdgeIndex(varargin{1}, m);
    labels = nelson.graph_algorithms.internal.graphPlotLabels(varargin{2}, numel(idx));
    perEdge = labels;
  else
    s = nelson.graph_algorithms.internal.graphPlotNodeIndex(varargin{1}, n, nodeNames);
    t = nelson.graph_algorithms.internal.graphPlotNodeIndex(varargin{2}, n, nodeNames);
    if numel(s) ~= numel(t)
      error('Nelson:graph_algorithms:endNodesMismatch', _('s and t must have the same number of elements.'));
    end
    pairLabels = nelson.graph_algorithms.internal.graphPlotLabels(varargin{3}, numel(s));
    idx = [];
    perEdge = {};
    for k = 1:numel(s)
      e = nelson.graph_algorithms.internal.graphPlotPairEdges(endNodes, s(k), t(k), directed);
      idx = [idx; e];
      perEdge = [perEdge, repmat(pairLabels(k), 1, numel(e))];
    end
  end
  current = get(H, 'EdgeLabel');
  if numel(current) ~= m
    current = repmat({''}, 1, m);
  end
  current(idx) = perEdge;
  set(H, 'EdgeLabel', current);
end
%=============================================================================
