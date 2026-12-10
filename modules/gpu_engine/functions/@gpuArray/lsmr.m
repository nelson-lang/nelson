%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, flag, relres, iter, resvec, lsvec] = lsmr(A, b, varargin)
  % least squares minimal residual on the device: the iterations of the host lsmr, with every
  % vector a gpuArray; A may be rectangular, a function handle A is called with 'notransp' and
  % 'transp'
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
  if maxit == 0
    return
  end
  u = u / beta;
  v = applyPreconditionersAdjoint(P1H, P2H, AHfun(u));
  alpha = iterativeScalar(norm(v));
  lsvec = alpha * beta;
  if alpha == 0
    flag = 0;
    return
  end
  v = v / alpha;
  alphabar = alpha;
  zetabar = alpha * beta;
  rhoPrevious = 1;
  rhobarPrevious = 1;
  cbarPrevious = 1;
  sbarPrevious = 0;
  betaDotted = 0;
  betaDoubledot = beta;
  rhoDottedPrevious = 1;
  thetaTildePrevious = 0;
  tauTildePrevious = 0;
  zetaPrevious = 0;
  h = v;
  hbarPrevious = zeros(n, 1, 'like', x);
  initialNormalResidual = lsvec(1);
  if initialNormalResidual == 0
    initialNormalResidual = 1;
  end
  for k = 1:maxit
    u = Afun(applyPreconditioners(P1, P2, v)) - alpha * u;
    beta = iterativeScalar(norm(u));
    if beta ~= 0
      u = u / beta;
    end
    vNext = applyPreconditionersAdjoint(P1H, P2H, AHfun(u)) - beta * v;
    alphaNext = iterativeScalar(norm(vNext));
    if alphaNext ~= 0
      vNext = vNext / alphaNext;
    end
    rho = hypot(alphabar, beta);
    if rho == 0
      flag = 4;
      iter = k - 1;
      return
    end
    c = alphabar / rho;
    s = beta / rho;
    theta = s * alphaNext;
    alphabar = c * alphaNext;
    thetabar = sbarPrevious * rho;
    rhobar = hypot(cbarPrevious * rho, theta);
    if rhobar == 0 || rhoPrevious == 0 || rhobarPrevious == 0
      flag = 4;
      iter = k - 1;
      return
    end
    cbar = cbarPrevious * rho / rhobar;
    sbar = theta / rhobar;
    zeta = cbar * zetabar;
    zetabar = -sbar * zetabar;
    hbar = h - (thetabar * rho / (rhoPrevious * rhobarPrevious)) * hbarPrevious;
    y = y + (zeta / (rho * rhobar)) * hbar;
    h = vNext - (theta / rho) * h;
    x = x0 + applyPreconditioners(P1, P2, y);
    betaHat = c * betaDoubledot;
    betaDoubledot = -s * betaDoubledot;
    rhoTilde = hypot(rhoDottedPrevious, thetabar);
    if rhoTilde == 0
      flag = 4;
      iter = k - 1;
      return
    end
    cTilde = rhoDottedPrevious / rhoTilde;
    sTilde = thetabar / rhoTilde;
    thetaTilde = sTilde * rhobar;
    rhoDotted = cTilde * rhobar;
    if rhoDotted == 0
      flag = 4;
      iter = k - 1;
      return
    end
    betaDotted = -sTilde * betaDotted + cTilde * betaHat;
    tauTilde = (zetaPrevious - thetaTildePrevious * tauTildePrevious) / rhoTilde;
    tauDotted = (zeta - thetaTilde * tauTilde) / rhoDotted;
    iter = k;
    resvec(end + 1, 1) = sqrt((betaDotted - tauDotted) ^ 2 + betaDoubledot ^ 2);
    lsvec(end + 1, 1) = abs(zetabar);
    relres = resvec(end) / normb;
    if relres <= tol || lsvec(end) <= tol * initialNormalResidual
      flag = 0;
      return
    end
    if alphaNext == 0 || beta == 0
      flag = 0;
      return
    end
    hbarPrevious = hbar;
    rhoPrevious = rho;
    rhobarPrevious = rhobar;
    cbarPrevious = cbar;
    sbarPrevious = sbar;
    rhoDottedPrevious = rhoDotted;
    thetaTildePrevious = thetaTilde;
    tauTildePrevious = tauTilde;
    zetaPrevious = zeta;
    v = vNext;
    alpha = alphaNext;
  end
end
%=============================================================================
