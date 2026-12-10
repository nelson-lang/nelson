%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, flag, relres, iter, resvec] = qmr(A, b, varargin)
  % quasi-minimal residual on the device: the iterations of the host qmr, with every vector a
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
  residual = b - Afun(x);
  resvec = iterativeScalar(norm(residual));
  relres = resvec(end) / normb;
  if relres <= tol
    flag = 0;
    return
  end
  vTilde = residual;
  wTilde = residual;
  y = applyPreconditioners(P1, [], vTilde);
  z = applyPreconditionersAdjoint([], P2H, wTilde);
  rho = iterativeScalar(norm(y));
  xi = iterativeScalar(norm(z));
  if rho == 0 || xi == 0 || ~isfinite(rho) || ~isfinite(xi)
    flag = 4;
    return
  end
  v = vTilde / rho;
  y = y / rho;
  w = wTilde / xi;
  z = z / xi;
  delta = iterativeScalar(z' * y);
  epsilon = 1;
  eta = -1;
  gamma = 1;
  theta = 0;
  for k = 1:maxit
    if delta == 0
      flag = 4;
      iter = k - 1;
      return
    end
    yTilde = applyPreconditioners([], P2, y);
    zTilde = applyPreconditionersAdjoint(P1H, [], z);
    if k == 1
      p = yTilde;
      q = zTilde;
      d = zeros(size(p), 'like', p);
    else
      p = yTilde - (xi * delta / epsilon) * p;
      q = zTilde - (rho * conj(delta) / conj(epsilon)) * q;
    end
    pTilde = Afun(p);
    epsilon = iterativeScalar(q' * pTilde);
    if epsilon == 0
      flag = 4;
      iter = k - 1;
      return
    end
    beta = epsilon / delta;
    if beta == 0
      flag = 4;
      iter = k - 1;
      return
    end
    vTilde = pTilde - beta * v;
    y = applyPreconditioners(P1, [], vTilde);
    rhoNext = iterativeScalar(norm(y));
    wTilde = AHfun(q) - conj(beta) * w;
    z = applyPreconditionersAdjoint([], P2H, wTilde);
    xiNext = iterativeScalar(norm(z));
    thetaNext = rhoNext / (gamma * abs(beta));
    gammaNext = 1 / sqrt(1 + thetaNext * thetaNext);
    if ~isfinite(thetaNext) || ~isfinite(gammaNext)
      flag = 4;
      iter = k - 1;
      return
    end
    etaNext = -eta * rho * (gammaNext * gammaNext) / (beta * gamma * gamma);
    d = etaNext * p + ((theta * gammaNext) * (theta * gammaNext)) * d;
    x = x + d;
    residual = b - Afun(x);
    resvec(end + 1, 1) = iterativeScalar(norm(residual));
    relres = resvec(end) / normb;
    iter = k;
    if relres <= tol
      flag = 0;
      return
    end
    if rhoNext == 0 || xiNext == 0 || ~isfinite(rhoNext) || ~isfinite(xiNext)
      flag = 4;
      return
    end
    v = vTilde / rhoNext;
    y = y / rhoNext;
    w = wTilde / xiNext;
    z = z / xiNext;
    rho = rhoNext;
    xi = xiNext;
    gamma = gammaNext;
    theta = thetaNext;
    eta = etaNext;
    delta = iterativeScalar(z' * y);
  end
end
%=============================================================================
