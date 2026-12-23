%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [A, B, C, D, E] = interconnect(A, B, C, D, E, inputMap, feedbackMap, outputMap)
  % closes u = inputMap * v + feedbackMap * y, and returns the model from v to outputMap * y
  n = size(A, 1);
  loop = eye(size(D, 1)) - D * feedbackMap;
  if rcond(loop) < eps
    % the outputs of the loop become algebraic states
    m = size(D, 1);
    if isempty(E)
      E = eye(n);
    end
    if n == 0
      A = zeros(0, 0);
    end
    A = [A, B * feedbackMap; C, -loop];
    E = [E, zeros(n, m); zeros(m, n + m)];
    B = [B * inputMap; D * inputMap];
    C = outputMap * [C, D * feedbackMap];
    D = outputMap * D * inputMap;
    return
  end
  if any(feedbackMap(:) ~= 0)
    outputsOfStates = loop \ C;
    outputsOfInputs = loop \ (D * inputMap);
    if n > 0
      A = A + B * feedbackMap * outputsOfStates;
    end
    B = B * inputMap + B * feedbackMap * outputsOfInputs;
    C = outputMap * outputsOfStates;
    D = outputMap * outputsOfInputs;
  else
    B = B * inputMap;
    C = outputMap * C;
    D = outputMap * D * inputMap;
  end
end
%=============================================================================
