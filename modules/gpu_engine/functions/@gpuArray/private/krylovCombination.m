%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function dx = krylovCombination(V, H, beta, k)
  % V(:, 1:k) * y with y the least-squares solution of H(1:k+1, 1:k) * y = beta * e1
  g = zeros(k + 1, 1);
  g(1) = beta;
  y = H(1:k + 1, 1:k) \ g;
  dx = y(1) * V{1};
  for j = 2:k
    dx = dx + y(j) * V{j};
  end
end
%=============================================================================
