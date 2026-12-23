%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = joinMetadata(sys, left, right, operation)
  % time unit, names, units and groups of the result of an operation
  sys.TimeUnitValue = mergeTimeUnit(left, right);
  [inputMode, outputMode] = channelModes(operation);
  [leftOutputs, leftInputs] = size(left);
  [rightOutputs, rightInputs] = size(right);
  sys.InputNameValue = lti.mergeCellMetadata(left.InputNameValue, leftInputs, ...
    right.InputNameValue, rightInputs, inputMode);
  sys.InputUnitValue = lti.mergeCellMetadata(left.InputUnitValue, leftInputs, ...
    right.InputUnitValue, rightInputs, inputMode);
  sys.InputGroupValue = lti.mergeGroups(left.InputGroupValue, leftInputs, right.InputGroupValue, inputMode);
  sys.OutputNameValue = lti.mergeCellMetadata(left.OutputNameValue, leftOutputs, ...
    right.OutputNameValue, rightOutputs, outputMode);
  sys.OutputUnitValue = lti.mergeCellMetadata(left.OutputUnitValue, leftOutputs, ...
    right.OutputUnitValue, rightOutputs, outputMode);
  sys.OutputGroupValue = lti.mergeGroups(left.OutputGroupValue, leftOutputs, right.OutputGroupValue, outputMode);
end
%=============================================================================
function [inputMode, outputMode] = channelModes(operation)
  switch operation
    case 'horizontal'
      inputMode = 'concat';
      outputMode = 'match';
    case 'vertical'
      inputMode = 'match';
      outputMode = 'concat';
    case 'append'
      inputMode = 'concat';
      outputMode = 'concat';
    case 'product'
      inputMode = 'right';
      outputMode = 'left';
    otherwise
      inputMode = 'match';
      outputMode = 'match';
  end
end
%=============================================================================
