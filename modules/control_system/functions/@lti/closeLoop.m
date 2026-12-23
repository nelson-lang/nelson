%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = closeLoop(left, right, sgn)
  % left / (1 - sgn * left * right), with the names of left
  if lti.isModelArray(left, right)
    sys = lti.mapModels(@(a, b) lti.closeLoop(a, b, sgn), left, right);
    return
  end
  [left, right] = lti.toCommonModel(left, right);
  if ~isequal(size(left), flip(size(right)))
    error('Nelson:control_system:dimagree:matrixDimensionsAgree', 'Matrix dimensions must agree.');
  end
  Ts = lti.resolveSampleTime(left, right);
  if (lti.hasChannelDelay(left) || lti.hasChannelDelay(right)) && ~(isstatic(right) && all(all(isZeroChannel(right))))
    if isa(left, 'frd')
      left = absorbResponseDelays(left);
      right = absorbResponseDelays(right);
    elseif Ts ~= 0 && ~isa(left, 'ss')
      left = lti.delaysAsPoles(left);
      right = lti.delaysAsPoles(right);
    else
      left = withInternalDelays(ss(left));
      right = withInternalDelays(ss(right));
    end
  end
  sys = closeLoopData(left, right, sgn, Ts);
  names = {'InputNameValue', 'InputUnitValue', 'InputGroupValue', ...
    'OutputNameValue', 'OutputUnitValue', 'OutputGroupValue'};
  for k = 1:numel(names)
    sys.(names{k}) = left.(names{k});
  end
  sys.TimeUnitValue = mergeTimeUnit(left, right);
end
%=============================================================================
function sys = withInternalDelays(sys)
  sys = absorbDelays(sys, sys.InputDelay, sys.OutputDelay);
  sys.InputDelayValue = 0;
  sys.OutputDelayValue = 0;
end
%=============================================================================
