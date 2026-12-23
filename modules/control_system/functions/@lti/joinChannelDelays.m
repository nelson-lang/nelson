%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [inputDelay, outputDelay, ioDelay, isCommon] = joinChannelDelays(left, right, operation)
  % delays of the result of an operation on tf or zpk models
  % isCommon is false when a channel would combine several delays
  isCommon = true;
  leftIn = left.InputDelay;
  leftOut = left.OutputDelay;
  leftIO = left.IODelay;
  rightIn = right.InputDelay;
  rightOut = right.OutputDelay;
  rightIO = right.IODelay;
  switch operation
    case 'horizontal'
      inputDelay = [leftIn; rightIn];
      outputDelay = min(leftOut, rightOut);
      ioDelay = [leftIO + (leftOut - outputDelay), rightIO + (rightOut - outputDelay)];
    case 'vertical'
      outputDelay = [leftOut; rightOut];
      inputDelay = min(leftIn, rightIn);
      ioDelay = [leftIO + (leftIn - inputDelay).'; rightIO + (rightIn - inputDelay).'];
    case 'append'
      inputDelay = [leftIn; rightIn];
      outputDelay = [leftOut; rightOut];
      ioDelay = blkdiag(leftIO, rightIO);
    case 'product'
      [leftIn, leftOut, rightIn, rightOut] = lti.moveGainDelay(left, leftIn, leftOut, right, rightIn, rightOut);
      inputDelay = rightIn;
      outputDelay = leftOut;
      [ioDelay, isCommon] = productDelay(left, right, leftIO, leftIn + rightOut, rightIO);
    case 'elementwise'
      inputDelay = zeros(size(leftIn));
      outputDelay = zeros(size(leftOut));
      ioDelay = lti.channelDelays(left) + lti.channelDelays(right);
    otherwise
      if isequal(leftIn, rightIn) && isequal(leftOut, rightOut) && isequal(leftIO, rightIO)
        inputDelay = leftIn;
        outputDelay = leftOut;
        ioDelay = leftIO;
        return
      end
      inputDelay = zeros(size(leftIn));
      outputDelay = zeros(size(leftOut));
      [ioDelay, isCommon] = commonDelay(lti.channelDelays(left), isZeroChannel(left), ...
        lti.channelDelays(right), isZeroChannel(right));
  end
end
%=============================================================================
function [delay, isCommon] = productDelay(left, right, leftIO, middle, rightIO)
  isLeftZero = isZeroChannel(left);
  isRightZero = isZeroChannel(right);
  delay = zeros(size(leftIO, 1), size(rightIO, 2));
  isZero = true(size(delay));
  isCommon = true;
  for k = 1:numel(middle)
    termDelay = leftIO(:, k) + middle(k) + rightIO(k, :);
    isTermZero = isLeftZero(:, k) | isRightZero(k, :);
    [delay, isTermCommon] = commonDelay(delay, isZero, termDelay, isTermZero);
    isCommon = isCommon && isTermCommon;
    isZero = isZero & isTermZero;
  end
end
%=============================================================================
function [delay, isCommon] = commonDelay(left, isLeftZero, right, isRightZero)
  isCommon = ~any(any(left ~= right & ~isLeftZero & ~isRightZero));
  delay = left;
  delay(isLeftZero) = right(isLeftZero);
end
%=============================================================================
