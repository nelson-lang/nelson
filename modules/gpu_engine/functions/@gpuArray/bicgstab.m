%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, flag, relres, iter, resvec] = bicgstab(A, b, varargin)
  % stabilized biconjugate gradients on the device: the iterations of the host bicgstab, with
  % every vector a gpuArray; the scalars of each iteration are read back to decide when to stop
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
  rt = r;
  p = r;
  v = zeros(n, 1, 'single', 'gpuArray');
  rho = 1;
  alpha = 1;
  omega = 1;
  resvec = double(gather(norm(r)));
  relres = resvec(end) / normb;
  if relres <= tol
    flag = 0;
    return
  end
  for k = 1:maxit
    rhoNext = double(gather(rt' * r));
    if abs(rhoNext) == 0
      flag = 4;
      iter = k - 1;
      return
    end
    if k == 1
      p = r;
    else
      beta = (rhoNext / rho) * (alpha / omega);
      p = r + beta * (p - omega * v);
    end
    phat = applyPreconditioners(P1, P2, p);
    v = Afun(phat);
    denominator = double(gather(rt' * v));
    if abs(denominator) == 0
      flag = 4;
      iter = k - 1;
      return
    end
    alpha = rhoNext / denominator;
    s = r - alpha * v;
    resvec(end + 1, 1) = double(gather(norm(s)));
    relres = resvec(end) / normb;
    if relres <= tol
      x = x + alpha * phat;
      iter = k - 0.5;
      flag = 0;
      return
    end
    shat = applyPreconditioners(P1, P2, s);
    t = Afun(shat);
    tt = double(gather(t' * t));
    if abs(tt) == 0
      flag = 4;
      iter = k - 1;
      return
    end
    omega = double(gather(t' * s)) / tt;
    x = x + alpha * phat + omega * shat;
    r = s - omega * t;
    resvec(end + 1, 1) = double(gather(norm(r)));
    relres = resvec(end) / normb;
    iter = k;
    if relres <= tol
      flag = 0;
      return
    end
    if abs(omega) == 0
      flag = 4;
      return
    end
    rho = rhoNext;
  end
end
%=============================================================================
