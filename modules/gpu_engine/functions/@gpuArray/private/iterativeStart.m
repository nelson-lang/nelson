%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [b, x, tol, maxit, P1, P2, P1H, P2H] = iterativeStart(n, b, args, transposeFlag, maxitDefault)
  % the optional arguments shared by the iterative solvers: tol, maxit, M1, M2, x0 (n unknowns)
  if nargin < 4
    transposeFlag = false;
  end
  if nargin < 5
    maxitDefault = min(n, 20);
  end
  b = gpuArray(b);
  tol = 1e-6;
  if numel(args) >= 1 && ~isempty(args{1})
    tol = double(gather(args{1}));
    if ~isscalar(tol) || tol < 0
      error('Nelson:linear_algebra:invalidTolerance', _('Tolerance must be a nonnegative scalar.'));
    end
  end
  maxit = maxitDefault;
  if numel(args) >= 2 && ~isempty(args{2})
    maxit = iterationCount(args{2});
  end
  P1 = [];
  P2 = [];
  P1H = [];
  P2H = [];
  if numel(args) >= 3
    [P1, P1H] = iterativePreconditioner(args{3}, transposeFlag);
  end
  if numel(args) >= 4
    [P2, P2H] = iterativePreconditioner(args{4}, transposeFlag);
  end
  if numel(args) >= 5 && ~isempty(args{5})
    x = gpuArray(args{5});
    if numel(x) ~= n
      error('Nelson:linear_algebra:initialGuessDimensionMismatch', _('Initial guess dimensions must agree.'));
    end
    x = reshape(x, n, 1);
  else
    x = zeros(n, 1, 'single', 'gpuArray');
  end
end
%=============================================================================
