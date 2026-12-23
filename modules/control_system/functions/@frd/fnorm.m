%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = fnorm(sys)
  % largest singular value of the response at each frequency
  if lti.isModelArray(sys)
    res = lti.mapModels(@fnorm, sys);
    return
  end
  sys = absorbResponseDelays(sys);
  count = numel(sys.FrequencyValue);
  values = zeros(1, 1, count);
  for k = 1:count
    values(k) = norm(sys.ResponseValue(:, :, k));
  end
  res = frd(values, sys.FrequencyValue, sys.TsValue, 'FrequencyUnit', sys.FrequencyUnitValue, ...
    'TimeUnit', sys.TimeUnitValue);
end
%=============================================================================
