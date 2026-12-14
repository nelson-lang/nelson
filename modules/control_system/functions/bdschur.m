%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = bdschur(varargin)
  % Block-diagonal Schur factorization
  % [T, B] = bdschur(A)
  % [T, B] = bdschur(A, CONDMAX)

  narginchk(1, 2);
  nargoutchk(0, 2);

  A = varargin{1};
  mustBeReal(A, 1);
  mustBeFinite(A, 1);

  if nargin > 1
    CONDMAX = varargin{2};
  else
    CONDMAX = 1e4;
  end
  mustBeReal(CONDMAX, 2);
  mustBeScalarOrEmpty(CONDMAX, 2);

  if isempty(A)
    T = A;
    B = A;
    varargout{1} = T;
    if nargout > 1
      varargout{2} = B;
    end
    return;
  end

  [rA, cA] = size(A);
  if (rA ~= cA)
    error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', 1, 'square matrix');
  end

  JOBX = 'U';
  SORT = 'S';
  % mb03rd expects a matrix already in real Schur form, so pass the Schur form
  % of A together with its orthogonal factor, not A itself
  [U, S] = schur(A);
  TOL = 0; % default lapack tolerance
  [A_OUT, X_OUT, ~, ~, ~, ~, INFO] = slicot_mb03rd(JOBX, SORT, CONDMAX, S, U, TOL);

  if (INFO(1) ~= 0)
    error('Nelson:control_system:slicotMb03rdError', 'slicot_mb03rd returned info = %d', INFO(1));
  end

  T = X_OUT;
  B = A_OUT;
  varargout{1} = T;
  if nargout > 1
    varargout{2} = B;
  end
end
