%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function L = laplacian(EndNodesData, N)
  % Internal: graph Laplacian D - A of a simple undirected graph.
  S = EndNodesData(:, 1);
  T = EndNodesData(:, 2);
  if any(S == T)
    error('Nelson:graph_algorithms:selfLoopsNotSupported', _('The Laplacian matrix needs a graph without self-loops.'));
  end
  if nelson.graph_algorithms.internal.query('ismultigraph', N, S, T, false)
    error('Nelson:graph_algorithms:multigraphNotSupported', ...
      _('The Laplacian matrix needs a graph without multiple edges.'));
  end
  A = sparse([S; T], [T; S], 1, N, N);
  L = diag(sum(A, 2)) - A;
  L = sparse(L);
end
%=============================================================================
