%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, flag, relres, iter, resvec] = gmres(A, b, restart, varargin)
  % restarted generalized minimal residual on the device: the iterations of the host gmres; the
  % Krylov basis stays on the device, the small Hessenberg least-squares problem is solved on
  % the host
  narginchk(2, 8);
  [Afun, ~, n] = iterativeOperator(A, b);
  [b, x, tol, maxit, P1, P2] = iterativeStart(n, b, varargin, false, min(n, 10));
  if nargin < 3 || isempty(restart)
    restart = n;
  else
    restart = iterationCount(restart);
    if restart == 0
      error('Nelson:gmres:invalidRestart', _('Restart must be a positive integer scalar.'));
    end
  end
  restart = min(restart, n);
  normb = iterativeScalar(norm(b));
  if normb == 0
    normb = 1;
  end
  flag = 1;
  relres = iterativeScalar(norm(b - Afun(x))) / normb;
  resvec = iterativeScalar(norm(applyPreconditioners(P1, P2, b - Afun(x))));
  iter = [0, 0];
  if relres <= tol
    flag = 0;
    return
  end
  if maxit == 0
    iter = [1, 0];
    return
  end
  for outer = 1:maxit
    r = applyPreconditioners(P1, P2, b - Afun(x));
    beta = iterativeScalar(norm(r));
    if beta == 0
      flag = 0;
      relres = 0;
      iter = [outer - 1, 0];
      return
    end
    V = {r / beta};
    H = zeros(restart + 1, restart);
    for inner = 1:restart
      [w, H] = arnoldiStep(Afun, P1, P2, V, H, inner);
      hNext = iterativeScalar(norm(w));
      H(inner + 1, inner) = hNext;
      if hNext ~= 0 && inner < restart
        V{inner + 1} = w / hNext;
      end
      candidate = x + krylovCombination(V, H, beta, inner);
      resvec(end + 1, 1) = iterativeScalar(norm(applyPreconditioners(P1, P2, b - Afun(candidate))));
      relres = iterativeScalar(norm(b - Afun(candidate))) / normb;
      iter = [outer, inner];
      if relres <= tol
        x = candidate;
        flag = 0;
        return
      end
      if hNext == 0
        x = candidate;
        flag = 4;
        return
      end
      if inner == restart
        x = candidate;
      end
    end
  end
end
%=============================================================================
