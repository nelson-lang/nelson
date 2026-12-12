%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = findEdge(EndNodesData, NodeData, N, directed, nOut, varargin)
  % Internal: every form of findedge.
  %   [s, t] = findedge(G)          all end nodes
  %   [s, t] = findedge(G, idx)     end nodes of edges idx
  %   idx = findedge(G, s, t)       first matching edge (0 when none)
  %   [idx, m] = findedge(G, s, t)  all matching edges, m: index of the pair
  args = varargin;
  allMatches = false;
  if ~isempty(args) && ischar(args{end}) && strcmp(args{end}, 'all')
    allMatches = true;
    args(end) = [];
  end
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
  s = nelson.graph_algorithms.internal.findNode(NodeData, N, args{1});
  t = nelson.graph_algorithms.internal.findNode(NodeData, N, args{2});
  [s, t] = expandPairs(s, t);
  valid = (s > 0) & (t > 0);
  S = EndNodesData(:, 1);
  T = EndNodesData(:, 2);
  if nOut > 1 || allMatches
    if any(valid)
      [idx, pair] = nelson.graph_algorithms.internal.query('findedges', N, S, T, directed, s(valid), t(valid));
      validPos = find(valid);
      pair = validPos(pair);
    else
      idx = zeros(0, 1);
      pair = zeros(0, 1);
    end
    varargout{1} = idx;
    varargout{2} = pair;
  else
    idx = zeros(numel(s), 1);
    if any(valid)
      idx(valid) = nelson.graph_algorithms.internal.query('findedge', N, S, T, directed, s(valid), t(valid));
    end
    varargout{1} = idx;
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
