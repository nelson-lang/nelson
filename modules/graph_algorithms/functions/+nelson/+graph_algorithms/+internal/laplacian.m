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
  % Internal: graph Laplacian D - A of the underlying simple graph (no self-loops).
  S = EndNodesData(:, 1);
  T = EndNodesData(:, 2);
  keep = S ~= T;
  S = S(keep);
  T = T(keep);
  A = sparse([S; T], [T; S], 1, N, N);
  A = spones(A);
  L = diag(sum(A, 2)) - A;
  L = sparse(L);
end
%=============================================================================
