%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, flag, relres, iter, resvec] = cgs(A, b, varargin)
  % conjugate gradients squared on the device: the iterations of the host cgs, with every vector
  % a gpuArray; the scalars of each iteration are read back to decide when to stop
  narginchk(2, 7);
  [Afun, ~, n] = iterativeOperator(A, b);
  [b, x, tol, maxit, P1, P2] = iterativeStart(n, b, varargin);
  normb = iterativeScalar(norm(b));
  if normb == 0
    normb = 1;
  end
  flag = 1;
  iter = 0;
  r = b - Afun(x);
  rt = r;
  q = r;
  p = r;
  rho = 1;
  resvec = iterativeScalar(norm(r));
  relres = resvec(end) / normb;
  if relres <= tol
    flag = 0;
    return
  end
  for k = 1:maxit
    rhoNext = iterativeScalar(rt' * r);
    if rhoNext == 0
      flag = 4;
      iter = k - 1;
      return
    end
    if k == 1
      u = r;
      p = u;
    else
      beta = rhoNext / rho;
      u = r + beta * q;
      p = u + beta * (q + beta * p);
    end
    vhat = Afun(applyPreconditioners(P1, P2, p));
    denominator = iterativeScalar(rt' * vhat);
    if denominator == 0
      flag = 4;
      iter = k - 1;
      return
    end
    alpha = rhoNext / denominator;
    q = u - alpha * vhat;
    uhat = applyPreconditioners(P1, P2, u + q);
    x = x + alpha * uhat;
    r = r - alpha * Afun(uhat);
    resvec(end + 1, 1) = iterativeScalar(norm(r));
    relres = resvec(end) / normb;
    iter = k;
    if relres <= tol
      flag = 0;
      return
    end
    rho = rhoNext;
  end
end
%=============================================================================
