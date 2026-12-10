%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [w, H] = arnoldiStep(Afun, P1, P2, V, H, k)
  % one step of the Arnoldi process (modified Gram-Schmidt): column k of H, and the new
  % direction w before its normalization
  w = applyPreconditioners(P1, P2, Afun(V{k}));
  for j = 1:k
    h = iterativeScalar(V{j}' * w);
    H(j, k) = h;
    w = w - h * V{j};
  end
end
%=============================================================================
