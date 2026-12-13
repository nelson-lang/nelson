%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = findEdge(EndNodesData, NodeData, N, directed, nOut, allMatches, varargin)
  % Internal: every form of findedge.
  %   [s, t] = findedge(G)          all end nodes
  %   [s, t] = findedge(G, idx)     end nodes of edges idx
  %   [idx, m] = findedge(G, s, t)  all matching edges (0 for a pair without edge),
  %                                 m: index of the pair
  % allMatches leaves out the pairs without edge.
  args = varargin;
  if numel(args) <= 1
    if isempty(args)
      idx = (1:size(EndNodesData, 1)).';
    else
      idx = args{1};
      if ~isnumeric(idx) || any(idx(:) < 1) || any(idx(:) ~= fix(idx(:))) || any(idx(:) > size(EndNodesData, 1))
        error('Nelson:graph_algorithms:invalidEdgeIndex', _('Edge indices must be positive integers not greater than the number of edges.'));
      end
      idx = double(idx(:));
    end
    varargout{1} = EndNodesData(idx, 1);
    if nOut > 1
      varargout{2} = EndNodesData(idx, 2);
    end
    return
  end
  s = nelson.graph_algorithms.internal.nodeIndex(NodeData, N, args{1});
  t = nelson.graph_algorithms.internal.nodeIndex(NodeData, N, args{2});
  [s, t] = expandPairs(s, t);
  if isempty(s)
    idx = zeros(0, 1);
    pair = zeros(0, 1);
  else
    [idx, pair] = nelson.graph_algorithms.internal.query('findedges', N, EndNodesData(:, 1), EndNodesData(:, 2), ...
      directed, s, t);
  end
  if ~allMatches
    % a pair without edge gives the edge index 0
    missing = find(accumarray([pair; 0] + 1, 1, [numel(s) + 1, 1]) == 0) - 1;
    if ~isempty(missing)
      pair = [pair; missing];
      idx = [idx; zeros(numel(missing), 1)];
      [~, order] = sortrows([pair, (1:numel(pair)).']);
      pair = pair(order);
      idx = idx(order);
    end
  end
  varargout{1} = idx;
  if nOut > 1
    varargout{2} = pair;
  end
end
%=============================================================================
function [s, t] = expandPairs(s, t)
  if numel(s) == 1 && numel(t) > 1
    s = repmat(s, numel(t), 1);
  elseif numel(t) == 1 && numel(s) > 1
    t = repmat(t, numel(s), 1);
  end
  if numel(s) ~= numel(t)
    error('Nelson:graph_algorithms:endNodesSizeMismatch', _('Source and target node vectors must have the same number of elements.'));
  end
end
%=============================================================================
