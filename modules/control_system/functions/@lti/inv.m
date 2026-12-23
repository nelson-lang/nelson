%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = inv(sys)
  if lti.isModelArray(sys)
    res = lti.mapModels(@inv, sys);
    return
  end
  [outputCount, inputCount] = size(sys);
  if outputCount ~= inputCount
    error('Nelson:control_system:squareModel', 'The model must have as many inputs as outputs.');
  end
  if lti.hasChannelDelay(sys)
    error('Nelson:control_system:noncausalInverse', 'The inverse of this model is noncausal, because of its time delays.');
  end
  res = lti.clearDescription(inverseData(sys));
  if ~isempty(sys.NameValue)
    res.NameValue = ['inv(', sys.NameValue, ')'];
  end
  res.InputNameValue = sys.OutputNameValue;
  res.InputUnitValue = sys.OutputUnitValue;
  res.InputGroupValue = sys.OutputGroupValue;
  res.OutputNameValue = sys.InputNameValue;
  res.OutputUnitValue = sys.InputUnitValue;
  res.OutputGroupValue = sys.InputGroupValue;
end
%=============================================================================
