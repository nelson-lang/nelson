%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = assignChannels(sys, outputs, inputs, value)
  if lti.hasChannelDelay(sys) || lti.hasChannelDelay(value)
    sys = assignDelays(sys, outputs, inputs, value);
  end
  terms = channelTerms(sys);
  terms(outputs, inputs) = channelTerms(value);
  assigned = tf.fromTerms(terms, lti.resolveSampleTime(sys, value));
  sys.NumeratorValue = assigned.NumeratorValue;
  sys.DenominatorValue = assigned.DenominatorValue;
  sys.VariableValue = lti.variableForSampleTime(mergeTfVariable(sys, value), assigned.TsValue);
  sys.TsValue = assigned.TsValue;
end
%=============================================================================
function sys = assignDelays(sys, outputs, inputs, value)
  hasChannelDelayOnly = all(sys.InputDelay == 0) && all(sys.OutputDelay == 0) ...
    && all(value.InputDelay == 0) && all(value.OutputDelay == 0);
  total = lti.channelDelays(sys);
  total(outputs, inputs) = lti.channelDelays(value);
  isZero = isZeroChannel(sys);
  isZero(outputs, inputs) = isZeroChannel(value);
  if hasChannelDelayOnly
    sys.IODelayValue = total;
  else
    % the delay of a channel without gain does not matter
    total(isZero) = Inf;
    total(:, all(isZero, 1)) = 0;
    [inputDelay, outputDelay, ioDelay] = lti.splitDelay(total);
    ioDelay(isZero) = 0;
    outputDelay(all(isZero, 2)) = 0;
    sys.InputDelayValue = inputDelay;
    sys.OutputDelayValue = outputDelay;
    sys.IODelayValue = ioDelay;
  end
end
%=============================================================================
