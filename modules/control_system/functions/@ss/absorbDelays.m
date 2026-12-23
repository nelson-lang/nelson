%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = absorbDelays(sys, inputDelay, outputDelay)
  % turns delays of the inputs and outputs into internal delays, after the existing ones
  inputs = find(inputDelay(:) ~= 0).';
  outputs = find(outputDelay(:) ~= 0).';
  if isempty(inputs) && isempty(outputs)
    return
  end
  [ny, nu] = size(sys);
  [A, B, C, D, E, delays] = fullMatrices(sys);
  n = size(A, 1);
  addedInputs = numel(inputs);
  addedOutputs = numel(outputs);
  % the delayed input is a new channel, fed by the original one
  B = [B, B(:, inputs)];
  D = [D, D(:, inputs)];
  B(:, inputs) = 0;
  D(:, inputs) = 0;
  C = [C; zeros(addedInputs, n)];
  D = [D; zeros(addedInputs, size(D, 2))];
  D(sub2ind(size(D), size(D, 1) - addedInputs + (1:addedInputs), inputs)) = 1;
  % the output before its delay is a new channel, and the output is its delayed value
  C = [C; C(outputs, :)];
  D = [D; D(outputs, :)];
  C(outputs, :) = 0;
  D(outputs, :) = 0;
  B = [B, zeros(n, addedOutputs)];
  D = [D, zeros(size(D, 1), addedOutputs)];
  D(sub2ind(size(D), outputs, size(D, 2) - addedOutputs + (1:addedOutputs))) = 1;
  delays = [delays; reshape(inputDelay(inputs), [], 1); reshape(outputDelay(outputs), [], 1)];
  sys = withMatrices(sys, A, B, C, D, E, delays);
end
%=============================================================================
