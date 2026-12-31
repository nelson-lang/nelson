%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [Y, X] = simulate(sys, U, T, x, method)
  % response to the inputs U from the initial state x
  % method: 'zoh' holds U between samples, 'foh' joins them, '' chooses
  if ~isempty(sys.InternalDelayValue) && any(x ~= 0)
    error('Nelson:control_system:initialStateDelay', ...
      'Initial states are not supported for models with internal delays.');
  end
  sys = explicitForm(sys);
  hasDelays = lti.hasChannelDelay(sys) || ~isempty(sys.InternalDelayValue);
  isContinuous = isct(sys);
  if hasDelays
    sys = absorbDelays(sys, sys.InputDelay, sys.OutputDelay);
    sys.InputDelayValue = 0;
    sys.OutputDelayValue = 0;
    if isContinuous
      if strcmp(method, 'foh')
        error('Nelson:control_system:wrongValue', 'The foh method is not supported for models with delays.');
      end
      [Y, X] = simulateDelays(closeZeroDelays(sys), U, T, x);
      return
    end
    sys = delaysAsStates(sys);
  elseif isContinuous
    if isempty(method)
      method = chooseMethod(U);
    end
    if strcmp(method, 'foh')
      [Y, X] = simulateLinear(sys, U, T, x);
      return
    end
    sys = c2d(sys, T(2) - T(1));
  end
  [A, B, C, D] = fullMatrices(sys);
  n = numel(x);
  x = [x; zeros(size(A, 1) - n, 1)];
  X = zeros(length(T), n);
  Y = zeros(length(T), size(C, 1));
  for k = 1:length(T)
    u = U(k, :).';
    X(k, :) = x(1:n);
    Y(k, :) = (C * x + D * u).';
    if ~isempty(A)
      x = A * x + B * u;
    end
  end
end
%=============================================================================
function method = chooseMethod(U)
  % like MATLAB: hold the input if it has a jump over 75% of its range
  method = 'zoh';
  steps = diff(U, 1, 1);
  if any(steps(:) ~= 0) && all(max(abs(steps), [], 1) <= 0.75 * (max(U, [], 1) - min(U, [], 1)))
    method = 'foh';
  end
end
%=============================================================================
function [Y, X] = simulateLinear(sys, U, T, x)
  % exact response of a continuous model when U is linear between samples
  [A, B, C, D] = fullMatrices(sys);
  h = T(2) - T(1);
  [n, m] = size(B);
  M = zeros(n + 2 * m);
  M(1:n, 1:n) = A * h;
  M(1:n, n + (1:m)) = B * h;
  M(n + (1:m), n + m + (1:m)) = eye(m);
  M = expm(M);
  Ad = M(1:n, 1:n);
  held = M(1:n, n + (1:m));
  ramp = M(1:n, n + m + (1:m));
  X = zeros(length(T), n);
  Y = zeros(length(T), size(C, 1));
  for k = 1:length(T)
    u = U(k, :).';
    X(k, :) = x.';
    Y(k, :) = (C * x + D * u).';
    if k < length(T)
      x = Ad * x + held * u + ramp * (U(k + 1, :).' - u);
    end
  end
end
%=============================================================================
function [Y, X] = simulateDelays(sys, U, T, x)
  % the delayed signals are linear between two steps, and can jump at each step
  [A, B, C, D, ~, delays] = fullMatrices(sys);
  [ny, nu] = size(sys);
  n = numel(x);
  count = numel(delays);
  sampleCount = numel(T);
  z = ny + (1:count);
  isLoop = any(any(B(:, nu + 1:end) ~= 0)) && any(any(C(z, :) ~= 0));
  perSample = stepsPerSample(delays, T(2) - T(1), sampleCount, isLoop);
  h = (T(2) - T(1)) / perSample;
  steps = max(round(delays / h), 1);
  inputCount = nu + count;
  M = zeros(n + 2 * inputCount);
  if n > 0
    M(1:n, 1:n) = A * h;
    M(1:n, n + (1:inputCount)) = B * h;
  end
  M(n + (1:inputCount), n + inputCount + (1:inputCount)) = eye(inputCount);
  M = expm(M);
  Ad = M(1:n, 1:n);
  held = M(1:n, n + (1:inputCount));
  ramp = M(1:n, n + inputCount + (nu + 1:inputCount));
  first = max(steps);
  total = (sampleCount - 1) * perSample;
  after = zeros(count, total + first + 2);
  before = after;
  % position of the delayed value of each channel in the stored values
  position = (first - steps) * count + (1:count).';
  Y = zeros(sampleCount, ny);
  X = zeros(sampleCount, n);
  for k = 0:total
    sample = floor(k / perSample) + 1;
    u = U(sample, :).';
    start = after(position + k * count);
    values = C * x + D * [u; start];
    after(:, k + first + 1) = values(z);
    if mod(k, perSample) == 0
      Y(sample, :) = values(1:ny).';
      X(sample, :) = x.';
    end
    final = before(position + (k + 1) * count);
    x = Ad * x + held * [u; start] + ramp * (final - start);
    values = C(z, :) * x + D(z, :) * [u; final];
    before(:, k + first + 2) = values;
  end
end
%=============================================================================
function count = stepsPerSample(delays, dt, sampleCount, isLoop)
  % steps that divide the sample time and, when possible, all the delays
  if isempty(delays)
    count = 1;
    return
  end
  largest = max(floor(20000 / sampleCount), 1);
  count = largest;
  for k = 1:largest
    ratio = delays * k / dt;
    if all(abs(ratio - round(ratio)) <= 1e-9 * max(ratio, 1))
      count = k;
      break
    end
  end
  if isLoop
    factor = ceil(dt / count / (min(delays) / 50));
    count = count * max(min(factor, floor(largest / count)), 1);
  end
end
%=============================================================================
