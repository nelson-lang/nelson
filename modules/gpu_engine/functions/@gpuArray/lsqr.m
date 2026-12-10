%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, flag, relres, iter, resvec, lsvec] = lsqr(A, b, varargin)
  % least squares QR on the device: the iterations of the host lsqr, with every vector a
  % gpuArray; A may be rectangular, a function handle A is called with 'notransp' and 'transp'
  narginchk(2, 7);
  [Afun, AHfun, n] = iterativeOperator(A, b, true, true);
  [b, x0, tol, maxit, P1, P2, P1H, P2H] = iterativeStart(n, b, varargin, true, min(n, 20));
  x = x0;
  normb = iterativeScalar(norm(b));
  zeroRightHandSide = normb == 0;
  if zeroRightHandSide
    normb = 1;
  end
  flag = 1;
  iter = 0;
  lsvec = zeros(0, 1);
  y = zeros(n, 1, 'like', x);
  u = b - Afun(x);
  beta = iterativeScalar(norm(u));
  resvec = beta;
  relres = beta / normb;
  if relres <= tol
    flag = 0;
    if zeroRightHandSide && beta == 0
      relres = NaN;
      return
    end
    lsvec = 0;
    return
  end
  u = u / beta;
  v = applyPreconditionersAdjoint(P1H, P2H, AHfun(u));
  alpha = iterativeScalar(norm(v));
  if alpha == 0
    flag = 4;
    lsvec = 0;
    return
  end
  v = v / alpha;
  w = v;
  phibar = beta;
  rhobar = alpha;
  normAEstimate = 0;
  normar = alpha * beta;
  for k = 1:maxit
    previousAlpha = alpha;
    u = Afun(applyPreconditioners(P1, P2, v)) - alpha * u;
    beta = iterativeScalar(norm(u));
    if beta ~= 0
      u = u / beta;
    end
    normAEstimate = hypot(hypot(normAEstimate, previousAlpha), beta);
    if normAEstimate ~= 0
      lsvec(end + 1, 1) = normar / normAEstimate;
    else
      lsvec(end + 1, 1) = 0;
    end
    v = applyPreconditionersAdjoint(P1H, P2H, AHfun(u)) - beta * v;
    alpha = iterativeScalar(norm(v));
    if alpha ~= 0
      v = v / alpha;
    end
    rho = hypot(rhobar, beta);
    if rho == 0
      flag = 4;
      iter = k - 1;
      return
    end
    c = rhobar / rho;
    s = beta / rho;
    theta = s * alpha;
    rhobar = -c * alpha;
    phi = c * phibar;
    phibar = s * phibar;
    y = y + (phi / rho) * w;
    w = v - (theta / rho) * w;
    x = x0 + applyPreconditioners(P1, P2, y);
    resvec(end + 1, 1) = abs(phibar);
    normar = alpha * abs(s * phi);
    if normAEstimate ~= 0
      leastSquaresResidual = normar / normAEstimate;
    else
      leastSquaresResidual = 0;
    end
    relres = resvec(end) / normb;
    iter = k;
    criterion = tol;
    if ~isempty(lsvec)
      criterion = criterion * lsvec(1);
    end
    if relres <= tol || leastSquaresResidual <= criterion
      lsvec(end + 1, 1) = leastSquaresResidual;
      flag = 0;
      return
    end
    if alpha == 0 || beta == 0
      flag = 0;
      return
    end
  end
end
%=============================================================================
