%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = joinData(left, right, operation, Ts)
  if strcmp(operation, 'elementwise')
    error('Nelson:control_system:elementwiseStateSpace', 'Element-wise product is not defined for state-space models.');
  end
  [outputs1, inputs1] = size(left);
  [outputs2, inputs2] = size(right);
  outputCount = outputs1 + outputs2;
  inputCount = inputs1 + inputs2;
  inputMap = eye(inputCount);
  outputMap = eye(outputCount);
  feedbackMap = zeros(inputCount, outputCount);
  switch operation
    case 'horizontal'
      outputMap = [eye(outputs1), eye(outputs2)];
    case 'vertical'
      inputMap = [eye(inputs1); eye(inputs2)];
    case 'sum'
      inputMap = [eye(inputs1); eye(inputs2)];
      outputMap = [eye(outputs1), eye(outputs2)];
    case 'product'
      inputMap = [zeros(inputs1, inputs2); eye(inputs2)];
      feedbackMap(1:inputs1, outputs1 + 1:end) = eye(inputs1);
      outputMap = [eye(outputs1), zeros(outputs1, outputs2)];
  end
  sys = joinWithMaps(left, right, inputMap, feedbackMap, outputMap, Ts);
end
%=============================================================================
