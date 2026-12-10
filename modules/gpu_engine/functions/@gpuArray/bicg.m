%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, flag, relres, iter, resvec] = bicg(A, b, varargin)
  % biconjugate gradients on the device: the iterations of the host bicg, with every vector a
  % gpuArray; a function handle A is called with 'notransp' and 'transp'
  narginchk(2, 7);
  [Afun, AHfun, n] = iterativeOperator(A, b, true);
  [b, x, tol, maxit, P1, P2, P1H, P2H] = iterativeStart(n, b, varargin, true);
  normb = iterativeScalar(norm(b));
  if normb == 0
    normb = 1;
  end
  flag = 1;
  iter = 0;
  r = b - Afun(x);
  rt = r;
  rho = 1;
  resvec = iterativeScalar(norm(r));
  relres = resvec(end) / normb;
  if relres <= tol
    flag = 0;
    return
  end
  for k = 1:maxit
    z = applyPreconditioners(P1, P2, r);
    zt = applyPreconditionersAdjoint(P1H, P2H, rt);
    rhoNext = iterativeScalar(zt' * r);
    if rhoNext == 0
      flag = 4;
      iter = k - 1;
      return
    end
    if k == 1
      p = z;
      pt = zt;
    else
      beta = rhoNext / rho;
      p = z + beta * p;
      pt = zt + conj(beta) * pt;
    end
    q = Afun(p);
    qt = AHfun(pt);
    denominator = iterativeScalar(pt' * q);
    if denominator == 0
      flag = 4;
      iter = k - 1;
      return
    end
    alpha = rhoNext / denominator;
    x = x + alpha * p;
    r = r - alpha * q;
    rt = rt - conj(alpha) * qt;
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
