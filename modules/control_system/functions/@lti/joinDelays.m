%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [inputDelay, outputDelay, leftRest, rightRest] = joinDelays(left, right, operation)
  % input and output delays of the result of an operation on state-space models
  % leftRest and rightRest are the {input, output} delays that become internal
  leftIn = left.InputDelay;
  leftOut = left.OutputDelay;
  rightIn = right.InputDelay;
  rightOut = right.OutputDelay;
  switch operation
    case 'horizontal'
      inputDelay = [leftIn; rightIn];
      outputDelay = min(leftOut, rightOut);
      leftRest = {zeros(size(leftIn)), leftOut - outputDelay};
      rightRest = {zeros(size(rightIn)), rightOut - outputDelay};
    case 'vertical'
      inputDelay = min(leftIn, rightIn);
      outputDelay = [leftOut; rightOut];
      leftRest = {leftIn - inputDelay, zeros(size(leftOut))};
      rightRest = {rightIn - inputDelay, zeros(size(rightOut))};
    case 'append'
      inputDelay = [leftIn; rightIn];
      outputDelay = [leftOut; rightOut];
      leftRest = {0, 0};
      rightRest = {0, 0};
    case 'product'
      [leftIn, leftOut, rightIn, rightOut] = lti.moveGainDelay(left, leftIn, leftOut, right, rightIn, rightOut);
      inputDelay = rightIn;
      outputDelay = leftOut;
      leftRest = {0, 0};
      rightRest = {0, leftIn + rightOut};
    otherwise
      inputDelay = min(leftIn, rightIn);
      outputDelay = min(leftOut, rightOut);
      leftRest = {leftIn - inputDelay, leftOut - outputDelay};
      rightRest = {rightIn - inputDelay, rightOut - outputDelay};
  end
end
%=============================================================================
