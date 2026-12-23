%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = closeZeroDelays(sys)
  % removes the internal delays that are equal to zero
  delays = sys.InternalDelayValue;
  zero = find(delays == 0).';
  if isempty(zero)
    return
  end
  others = find(delays ~= 0).';
  [ny, nu] = size(sys);
  [A, B, C, D, E] = fullMatrices(sys);
  inputMap = eye(size(D, 2));
  outputMap = eye(size(D, 1));
  feedbackMap = zeros(size(D, 2), size(D, 1));
  for k = zero
    feedbackMap(nu + k, ny + k) = 1;
  end
  [A, B, C, D, E] = ss.interconnect(A, B, C, D, E, inputMap(:, [1:nu, nu + others]), ...
    feedbackMap, outputMap([1:ny, ny + others], :));
  sys = withMatrices(sys, A, B, C, D, E, delays(others));
end
%=============================================================================
