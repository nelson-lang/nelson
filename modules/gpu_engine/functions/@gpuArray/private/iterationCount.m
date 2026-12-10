%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function count = iterationCount(value)
  % a nonnegative integer scalar (maxit, restart)
  count = double(gather(value));
  if ~isscalar(count) || ~isreal(count) || count < 0 || ~isfinite(count) || count ~= fix(count)
    error('Nelson:linear_algebra:expectedNonNegativeInteger', _('Expected a nonnegative integer scalar.'));
  end
end
%=============================================================================
