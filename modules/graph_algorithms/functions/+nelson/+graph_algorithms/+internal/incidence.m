%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function I = incidence(EndNodesData, N)
  % Internal: node-edge incidence matrix, -1 at the source, +1 at the target.
  S = EndNodesData(:, 1);
  T = EndNodesData(:, 2);
  M = numel(S);
  if any(S == T)
    error('Nelson:graph_algorithms:selfLoopsIncidence', _('Incidence matrix is not defined for graphs with self-loops.'));
  end
  I = sparse([S; T], [(1:M).'; (1:M).'], [-ones(M, 1); ones(M, 1)], N, M);
end
%=============================================================================
