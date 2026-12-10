%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, flag, relres, iter, resvec] = pcg(A, b, varargin)
  % preconditioned conjugate gradients on the device: the iterations of the host pcg, with every
  % vector a gpuArray; the scalars of each iteration are read back to decide when to stop
  narginchk(2, 7);
  [Afun, ~, n] = iterativeOperator(A, b);
  [b, x, tol, maxit, P1, P2] = iterativeStart(n, b, varargin);
  normb = double(gather(norm(b)));
  if normb == 0
    normb = 1;
  end
  flag = 1;
  iter = 0;
  r = b - Afun(x);
  resvec = double(gather(norm(r)));
  relres = resvec(end) / normb;
  if relres <= tol
    flag = 0;
    return
  end
  z = applyPreconditioners(P1, P2, r);
  p = z;
  rho = double(gather(r' * z));
  if isBreakdown(rho)
    flag = 4;
    return
  end
  for k = 1:maxit
    q = Afun(p);
    denominator = double(gather(p' * q));
    if isBreakdown(denominator)
      flag = 4;
      iter = k - 1;
      return
    end
    alpha = rho / denominator;
    x = x + alpha * p;
    r = r - alpha * q;
    resvec(end + 1, 1) = double(gather(norm(r)));
    relres = resvec(end) / normb;
    iter = k;
    if relres <= tol
      flag = 0;
      return
    end
    z = applyPreconditioners(P1, P2, r);
    rhoNext = double(gather(r' * z));
    if isBreakdown(rhoNext)
      flag = 4;
      return
    end
    p = z + (rhoNext / rho) * p;
    rho = rhoNext;
  end
end
%=============================================================================
function tf = isBreakdown(value)
  tf = ~isfinite(abs(value)) || value == 0;
end
%=============================================================================
