%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [EndNodesData, EdgeData] = flipEdge(EndNodesData, EdgeData, NodeData, N, varargin)
  % Internal: flipedge(G), flipedge(G, idx), flipedge(G, s, t)
  M = size(EndNodesData, 1);
  if isempty(varargin)
    idx = (1:M).';
  elseif numel(varargin) == 1
    idx = varargin{1};
    if ~isnumeric(idx) || any(idx(:) < 1) || any(idx(:) ~= fix(idx(:))) || any(idx(:) > M)
      error('Nelson:graph_algorithms:invalidEdgeIndex', _('Edge indices must be positive integers not greater than the number of edges.'));
    end
  elseif numel(varargin) == 2
    idx = nelson.graph_algorithms.internal.findEdge(EndNodesData, NodeData, N, true, 1, false, varargin{1}, ...
      varargin{2});
    if any(idx == 0)
      error('Nelson:graph_algorithms:edgeNotFound', _('Every (source, target) pair must be an edge of the graph.'));
    end
  else
    error('Nelson:graph_algorithms:invalidSyntax', _('Wrong number of input arguments.'));
  end
  EndNodesData(idx, :) = EndNodesData(idx, [2 1]);
  [S, T, order] = nelson.graph_algorithms.internal.sort_edges(EndNodesData(:, 1), EndNodesData(:, 2), true);
  EndNodesData = [S, T];
  EdgeData = EdgeData(order, :);
end
%=============================================================================
