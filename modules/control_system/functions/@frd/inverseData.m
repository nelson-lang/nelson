%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = inverseData(sys)
  for k = 1:numel(sys.FrequencyValue)
    sys.ResponseValue(:, :, k) = inverse(sys.ResponseValue(:, :, k));
  end
end
%=============================================================================
function value = inverse(value)
  if isscalar(value)
    value = 1 / value;
  elseif rcond(value) == 0
    value = Inf(size(value));
  else
    value = inv(value);
  end
end
%=============================================================================
