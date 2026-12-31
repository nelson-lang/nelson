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

  if nargin > 1 && ~isempty(varargin{2})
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

  [T, B] = nelson.linear_algebra.internal.bdschur(double(A), double(CONDMAX));
  varargout{1} = T;
  if nargout > 1
    varargout{2} = B;
  end
end
