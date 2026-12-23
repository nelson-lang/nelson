%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = selectPoints(sys, index)
  % keeps some of the frequencies
  if lti.isModelArray(sys)
    sys = lti.mapModels(@(x) selectPoints(x, index), sys);
    return
  end
  sys.FrequencyValue = reshape(sys.FrequencyValue(index), [], 1);
  sys.ResponseValue = sys.ResponseValue(:, :, index);
end
%=============================================================================
