%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [EndNodesData, EdgeData] = rmEdge(EndNodesData, EdgeData, NodeData, N, directed, varargin)
  % Internal: rmedge(G, s, t) removes every edge between s and t; rmedge(G, idx).
  if numel(varargin) == 1
    idx = varargin{1};
    M = size(EndNodesData, 1);
    if islogical(idx)
      idx = find(idx);
    end
    if ~isnumeric(idx) || any(idx(:) < 1) || any(idx(:) ~= fix(idx(:))) || any(idx(:) > M)
      error('Nelson:graph_algorithms:invalidEdgeIndex', _('Edge indices must be positive integers not greater than the number of edges.'));
    end
  elseif numel(varargin) == 2
    idx = nelson.graph_algorithms.internal.findEdge(EndNodesData, NodeData, N, directed, 1, true, varargin{1}, ...
      varargin{2});
  else
    error('Nelson:graph_algorithms:invalidSyntax', _('Wrong number of input arguments.'));
  end
  keep = true(size(EndNodesData, 1), 1);
  keep(idx(:)) = false;
  EndNodesData = EndNodesData(keep, :);
  EdgeData = EdgeData(keep, :);
end
%=============================================================================
