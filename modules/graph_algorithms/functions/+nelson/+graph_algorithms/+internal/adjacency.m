%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function A = adjacency(EndNodesData, EdgeData, N, directed, varargin)
  % Internal: adjacency(G), adjacency(G, 'weighted'), adjacency(G, weights)
  S = EndNodesData(:, 1);
  T = EndNodesData(:, 2);
  M = numel(S);
  weighted = ~isempty(varargin);
  if ~weighted
    w = ones(M, 1);
  else
    opt = varargin{1};
    if (ischar(opt) || isstring(opt)) && strcmpi(char(opt), 'weighted')
      if ~any(strcmp(EdgeData.Properties.VariableNames, 'Weight'))
        w = ones(M, 1);
      else
        w = double(EdgeData.Weight);
      end
    elseif isnumeric(opt) || islogical(opt)
      w = opt(:);
      if numel(w) ~= M
        error('Nelson:graph_algorithms:invalidWeights', _('Weights must have one element per edge.'));
      end
      w = double(w);
    else
      error('Nelson:graph_algorithms:invalidOption', _('Invalid adjacency option.'));
    end
    if nelson.graph_algorithms.internal.query('ismultigraph', N, S, T, directed)
      error('Nelson:graph_algorithms:multigraphNotSupported', ...
        _('A weighted adjacency matrix needs a graph without multiple edges: call simplify first.'));
    end
  end
  if directed
    A = sparse(S, T, w, N, N);
  else
    loops = (S == T);
    A = sparse([S; T(~loops)], [T; S(~loops)], [w; w(~loops)], N, N);
  end
  if ~weighted
    % parallel edges give a single nonzero entry
    A = spones(A);
  end
end
%=============================================================================
