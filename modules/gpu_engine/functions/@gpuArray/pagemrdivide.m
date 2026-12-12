%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = pagemrdivide(B, A)
  % B(:,:,k) / A(:,:,k) = (A(:,:,k).' \ B(:,:,k).').' for square real pages of up to 16 rows
  narginchk(2, 2);
  nargoutchk(0, 2);
  if nargout < 2 && isnumeric(A) && isnumeric(B) && isfloat(A) && isfloat(B) && isreal(A) ...
      && isreal(B) && ndims(A) >= 2 && ndims(B) >= 2 && size(A, 1) == size(A, 2) ...
      && size(A, 1) <= 16 && size(A, 1) == size(B, 2) && size(B, 1) + size(A, 1) <= 32 ...
      && numel(A) > 0 && numel(B) > 0
    varargout{1} = pagetranspose(pagemldivide(pagetranspose(A), pagetranspose(B)));
    return;
  end
  [varargout{1:max(nargout, 1)}] = nelson.gpu.internal.host('pagemrdivide', B, A);
end
%=============================================================================
