%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = conjugateData(sys)
  % sys is already transposed
  [A, B, C, D, E] = fullMatrices(sys);
  A = conj(A);
  B = conj(B);
  C = conj(C);
  D = conj(D);
  E = conj(E);
  n = size(A, 1);
  if n == 0
    res = ss(D);
    res.TsValue = sys.TsValue;
  elseif sys.TsValue == 0
    res = ss(-A, -B, C, D, 0);
    res.E = E;
  elseif isempty(E) && rcond(A) > eps
    X = A \ B;
    res = ss(inv(A), X, -(C / A), D - C * X, sys.TsValue);
  else
    % states [x; v; w] with v = B * u and w the next value of v
    if isempty(E)
      E = eye(n);
    end
    m = zeros(n);
    res = ss([E, m, -eye(n); m, m, eye(n); m, eye(n), m], [zeros(2 * n, size(B, 2)); -B], ...
      [C, zeros(size(C, 1), 2 * n)], D, sys.TsValue);
    res.E = blkdiag(A, eye(n), m);
  end
  res.TimeUnitValue = sys.TimeUnitValue;
end
%=============================================================================
