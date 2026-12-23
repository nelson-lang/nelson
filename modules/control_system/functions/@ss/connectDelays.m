%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = connectDelays(sys, delays)
  % closes the last channels of the model with internal delays
  delays = lti.validateDelay(delays, [numel(delays), 1], sys.TsValue);
  delays = lti.expandDelay(delays, [numel(delays), 1]);
  [A, B, C, D, E, current] = fullMatrices(sys);
  [ny, nu] = size(sys);
  if ~isempty(current) || numel(delays) >= min(ny, nu)
    error('Nelson:control_system:delayCount', 'The number of delays must be lower than the number of inputs and outputs.');
  end
  model = ss();
  model.TsValue = sys.TsValue;
  model.TimeUnitValue = sys.TimeUnitValue;
  sys = withMatrices(model, A, B, C, D, E, delays);
end
%=============================================================================
