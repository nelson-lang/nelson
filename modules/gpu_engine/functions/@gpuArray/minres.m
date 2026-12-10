%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, flag, relres, iter, resvec] = minres(A, b, varargin)
  % minimum residual on the device: the iterations of the host minres; the Krylov basis stays on
  % the device, the small Hessenberg least-squares problem is solved on the host
  narginchk(2, 7);
  [Afun, ~, n] = iterativeOperator(A, b);
  [b, x0, tol, maxit, P1, P2] = iterativeStart(n, b, varargin);
  x = x0;
  normb = iterativeScalar(norm(b));
  if normb == 0
    normb = 1;
  end
  flag = 1;
  iter = 0;
  r = b - Afun(x);
  resvec = iterativeScalar(norm(r));
  relres = resvec / normb;
  if relres <= tol
    flag = 0;
    return
  end
  r = applyPreconditioners(P1, P2, r);
  beta = iterativeScalar(norm(r));
  if beta == 0
    flag = 4;
    return
  end
  steps = max(maxit, 1);
  V = {r / beta};
  H = zeros(steps + 1, steps);
  for k = 1:steps
    [w, H] = arnoldiStep(Afun, P1, P2, V, H, k);
    hNext = iterativeScalar(norm(w));
    H(k + 1, k) = hNext;
    if hNext ~= 0 && k < steps
      V{k + 1} = w / hNext;
    end
    x = x0 + krylovCombination(V, H, beta, k);
    resvec(end + 1, 1) = iterativeScalar(norm(b - Afun(x)));
    relres = resvec(end) / normb;
    iter = k;
    if relres <= tol
      flag = 0;
      return
    end
    if hNext == 0
      flag = 4;
      return
    end
  end
end
%=============================================================================
