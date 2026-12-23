%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = absorbResponseDelays(sys)
  % the delays become a part of the phase of the response
  if ~lti.hasChannelDelay(sys)
    return
  end
  w = sys.FrequencyValue * frd.unitFactor(sys.FrequencyUnitValue, sys.TimeUnitValue);
  if sys.TsValue ~= 0
    w = w * sys.TsValue;
  end
  total = lti.channelDelays(sys);
  sys.ResponseValue = sys.ResponseValue .* exp(-1i * total .* reshape(w, 1, 1, []));
  sys.InputDelayValue = 0;
  sys.OutputDelayValue = 0;
  sys.IODelayValue = 0;
end
%=============================================================================
