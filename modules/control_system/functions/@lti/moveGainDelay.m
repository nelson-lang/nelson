%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [leftIn, leftOut, rightIn, rightOut] = moveGainDelay(left, leftIn, leftOut, right, rightIn, rightOut)
  % a gain applied channel by channel keeps the delays of the channels
  if isDiagonalGain(left)
    leftOut = rightOut;
    rightOut(:) = 0;
  elseif isDiagonalGain(right)
    rightIn = leftIn;
    leftIn(:) = 0;
  end
end
%=============================================================================
function res = isDiagonalGain(sys)
  res = isstatic(sys) && ~lti.hasChannelDelay(sys) && size(sys, 1) == size(sys, 2);
  if res
    offDiagonal = ~isZeroChannel(sys) & ~eye(size(sys, 1));
    res = ~any(offDiagonal(:));
  end
end
%=============================================================================
