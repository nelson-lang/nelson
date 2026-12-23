%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = mrdivide(left, right)
  if lti.isModelArray(left, right)
    sys = lti.mapModels(@mrdivide, left, right);
    return
  end
  [left, right] = lti.toCommonModel(left, right);
  sys = lti.undefinedQuotient(left * inv(right));
  if isa(sys, 'frd') && ~issiso(sys) == ~issiso(right) && ~lti.hasChannelDelay(left)
    % more accurate than the product with the inverse
    for k = 1:numel(sys.FrequencyValue)
      sys.ResponseValue(:, :, k) = left.ResponseValue(:, :, k) / right.ResponseValue(:, :, k);
    end
  end
end
%=============================================================================
