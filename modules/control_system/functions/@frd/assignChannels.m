%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = assignChannels(sys, outputs, inputs, value)
  if lti.hasChannelDelay(sys) || lti.hasChannelDelay(value)
    sys = absorbResponseDelays(sys);
    value = absorbResponseDelays(value);
  end
  sys.TsValue = lti.resolveSampleTime(sys, value);
  sys.ResponseValue(outputs, inputs, :) = value.ResponseValue;
end
%=============================================================================
