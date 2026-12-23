%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = withChannelDelay(sys, value)
  % sys without internal delay, and value the delay between each input and each output
  if all(value(:) == 0)
    return
  end
  outputDelay = min(value, [], 2);
  rest = value - outputDelay;
  inputDelay = min(rest, [], 1).';
  rest = rest - inputDelay.';
  sys = addSeparateDelays(sys, rest);
  separateCount = numel(sys.InternalDelayValue);
  sys = absorbDelays(sys, inputDelay, outputDelay);
  inputCount = nnz(inputDelay);
  total = numel(sys.InternalDelayValue);
  sys = orderDelays(sys, [separateCount + (1:inputCount), 1:separateCount, separateCount + inputCount + 1:total]);
end
%=============================================================================
function sys = orderDelays(sys, order)
  [A, B, C, D, E, delays] = fullMatrices(sys);
  [ny, nu] = size(sys);
  rows = [1:ny, ny + order];
  columns = [1:nu, nu + order];
  sys = withMatrices(sys, A, B(:, columns), C(rows, :), D(rows, columns), E, delays(order));
end
%=============================================================================
function sys = addSeparateDelays(sys, value)
  if ~any(value(:))
    return
  end
  [ny, nu] = size(sys);
  [states, isShared] = statesOfInputs(sys);
  if isShared
    sys = separateInputs(sys);
    states = statesOfInputs(sys);
  end
  [A, B, C, D, E] = fullMatrices(sys);
  delays = zeros(0, 1);
  [outputs, inputs] = find(value ~= 0);
  for k = 1:numel(outputs)
    i = outputs(k);
    j = inputs(k);
    % the contribution of the input to the output goes through a delay
    row = zeros(1, size(C, 2));
    row(states(:, j)) = C(i, states(:, j));
    gain = zeros(1, size(D, 2));
    gain(j) = D(i, j);
    C(i, states(:, j)) = 0;
    D(i, j) = 0;
    C = [C; row];
    D = [D; gain];
    B = [B, zeros(size(B, 1), 1)];
    D = [D, zeros(size(D, 1), 1)];
    D(i, end) = 1;
    delays = [delays; value(i, j)];
  end
  sys = withMatrices(sys, A, B, C, D, E, delays);
end
%=============================================================================
function [states, isShared] = statesOfInputs(sys)
  [A, B, ~, ~, E] = fullMatrices(sys);
  states = B ~= 0;
  links = A ~= 0;
  if ~isempty(E)
    links = links | E ~= 0;
  end
  for j = 1:size(states, 2)
    changed = any(states(:, j));
    while changed
      next = states(:, j) | any(links(:, states(:, j)), 2);
      changed = ~isequal(next, states(:, j));
      states(:, j) = next;
    end
  end
  isShared = any(sum(states, 2) > 1);
end
%=============================================================================
function res = separateInputs(sys)
  % each input gets its own states
  parts = removeIsolatedStates(selectChannels(sys, 1:size(sys, 1), 1));
  for j = 2:size(sys, 2)
    part = removeIsolatedStates(selectChannels(sys, 1:size(sys, 1), j));
    parts = joinData(parts, part, 'horizontal', sys.TsValue);
  end
  [A, B, C, D, E] = fullMatrices(parts);
  res = withMatrices(sys, A, B, C, D, E, []);
  for name = {'StateNameValue', 'StatePathValue', 'StateUnitValue'}
    res.(name{1}) = parts.(name{1});
  end
end
%=============================================================================
