%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = joinModels(left, right, operation)
  % operation: 'sum', 'elementwise', 'product', 'horizontal', 'vertical' or 'append'
  if lti.isModelArray(left, right)
    sys = lti.mapModels(@(a, b) lti.joinModels(a, b, operation), left, right);
    return
  end
  [left, right] = lti.toCommonModel(left, right);
  [left, right] = expandScalar(left, right, operation);
  checkSizes(size(left), size(right), operation);
  Ts = lti.resolveSampleTime(left, right);
  delays = {0, 0, 0};
  if lti.hasChannelDelay(left) || lti.hasChannelDelay(right)
    [left, right, delays, isJoined] = prepareDelays(left, right, operation, Ts);
    if ~isJoined
      sys = lti.joinModels(left, right, operation);
      return
    end
  end
  sys = joinData(left, right, operation, Ts);
  sys = joinMetadata(sys, left, right, operation);
  sys.InputDelayValue = delays{1};
  sys.OutputDelayValue = delays{2};
  if ~isa(sys, 'ss')
    sys.IODelayValue = delays{3};
  end
end
%=============================================================================
function [left, right, delays, isJoined] = prepareDelays(left, right, operation, Ts)
  % delays are those of the result, and the models keep the delays that cannot be moved out
  isJoined = true;
  if isa(left, 'ss')
    [inputDelay, outputDelay, leftRest, rightRest] = lti.joinDelays(left, right, operation);
    left = withoutDelays(absorbDelays(left, leftRest{1}, leftRest{2}));
    right = withoutDelays(absorbDelays(right, rightRest{1}, rightRest{2}));
    delays = {inputDelay(:), outputDelay(:), 0};
    return
  end
  [inputDelay, outputDelay, ioDelay, isCommon] = lti.joinChannelDelays(left, right, operation);
  delays = {inputDelay(:), outputDelay(:), ioDelay};
  if isCommon
    return
  end
  isJoined = false;
  if isa(left, 'frd')
    left = absorbResponseDelays(left);
    right = absorbResponseDelays(right);
  elseif Ts == 0
    left = ss(left);
    right = ss(right);
  else
    left = lti.delaysAsPoles(left);
    right = lti.delaysAsPoles(right);
  end
end
%=============================================================================
function sys = withoutDelays(sys)
  sys.InputDelayValue = 0;
  sys.OutputDelayValue = 0;
end
%=============================================================================
function [left, right] = expandScalar(left, right, operation)
  isLeftScalar = issiso(left);
  if isLeftScalar == issiso(right) || ~any(strcmp(operation, {'sum', 'elementwise', 'product'}))
    return
  end
  if strcmp(operation, 'product')
    if isLeftScalar && size(right, 1) ~= 1
      left = repeatOnDiagonal(left, size(right, 1));
      left.OutputNameValue = right.OutputNameValue;
      left.OutputUnitValue = right.OutputUnitValue;
      left.OutputGroupValue = right.OutputGroupValue;
    elseif ~isLeftScalar && size(left, 2) ~= 1
      right = repeatOnDiagonal(right, size(left, 2));
      right.InputNameValue = left.InputNameValue;
      right.InputUnitValue = left.InputUnitValue;
      right.InputGroupValue = left.InputGroupValue;
    end
  elseif isLeftScalar
    left = selectChannels(withoutChannels(left), ones(1, size(right, 1)), ones(1, size(right, 2)));
  else
    right = selectChannels(withoutChannels(right), ones(1, size(left, 1)), ones(1, size(left, 2)));
  end
end
%=============================================================================
function sys = repeatOnDiagonal(sys, count)
  item = withoutChannels(sys);
  sys = item;
  for k = 2:count
    sys = joinData(sys, item, 'append', item.TsValue);
  end
  sys.TimeUnitValue = item.TimeUnitValue;
  sys.InputDelayValue = item.InputDelayValue;
  sys.OutputDelayValue = item.OutputDelayValue;
  if ~isa(sys, 'ss')
    sys.IODelayValue = item.IODelayValue;
  end
end
%=============================================================================
function sys = withoutChannels(sys)
  sys.InputNameValue = {};
  sys.InputUnitValue = {};
  sys.InputGroupValue = [];
  sys.OutputNameValue = {};
  sys.OutputUnitValue = {};
  sys.OutputGroupValue = [];
end
%=============================================================================
function checkSizes(leftSize, rightSize, operation)
  switch operation
    case 'horizontal'
      if leftSize(1) ~= rightSize(1)
        error('Nelson:control_system:systemsOutputIncompatible', 'dimensions of systems output is incompatible.');
      end
      return
    case 'vertical'
      if leftSize(2) ~= rightSize(2)
        error('Nelson:control_system:systemsInputIncompatible', 'dimensions of systems input is incompatible.');
      end
      return
    case 'product'
      isValid = leftSize(2) == rightSize(1);
    case 'append'
      isValid = true;
    otherwise
      isValid = isequal(leftSize, rightSize);
  end
  if ~isValid
    error('Nelson:control_system:dimagree:matrixDimensionsAgree', 'Matrix dimensions must agree.');
  end
end
%=============================================================================
