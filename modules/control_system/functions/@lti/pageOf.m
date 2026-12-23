%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = pageOf(value, k)
  % part of a value for the model number k
  if (isnumeric(value) || iscell(value)) && ndims(value) > 2
    value = value(:, :, min(k, size(value(1, 1, :), 3)));
  end
end
%=============================================================================
