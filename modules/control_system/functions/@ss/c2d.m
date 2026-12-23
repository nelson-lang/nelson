%=============================================================================
% Copyright (c) 2017 September Daniel Mårtensson (Swedish Embedded Control Systems Toolbox)
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = c2d(varargin)
  % Convert model from continuous to discrete time
  % sysd = c2d(sysc, Ts)
  % sysd = c2d(sysc, Ts, method)
  % sysd = c2d(sysc, Ts, 'prewarp', w0)
  % sysd = c2d(sysc, Ts, options)
  if lti.isModelArray(varargin{:})
    varargout = lti.mapOutputs(nargout, @c2d, varargin);
    return
  end

  narginchk(2, 4);
  % [sysd, G] = c2d(...), where the discrete state is G * [x; u]
  nargoutchk(0, 2);

  sys = varargin{1};
  Ts = varargin{2};
  mustBeNumeric(Ts, 2);
  if ~isscalar(Ts);
    error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', 2, 'scalar');
  end

  if ~isct(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'Continuous model');
  end
  if (Ts <= 0)
    error('Nelson:control_system:invalidSampleTime', 'Ts must be finite positive scalar.');
  end

  [method, w0, options] = lti.conversionMethod(varargin, true);

  if method == 'M' || method == 'L'
    if nargout > 1
      error('Nelson:control_system:matchedStateMap', 'The matched method does not return a second output.');
    end
    varargout{1} = fromTransferFunction(sys, Ts, method, options);
    return
  end
  n = size(sys.A, 1);
  stateMap = [eye(n), zeros(n, size(sys, 2))];
  if method == 'Z'
    sysd = c2d_zoh(sys, Ts);
  elseif method == 'F'
    [sysd, stateMap] = c2d_foh(sys, Ts);
  elseif method == 'I'
    sysd = c2d_impulse(sys, Ts);
  else
    [sys, inputFilters, outputFilters] = separateFractionalDelays(sys, Ts, options.ThiranOrder);
    if (method == 'T')
      beta = 2 / Ts;
    else
      beta = w0 / tan(w0 * (Ts / 2));
      if (w0 >= pi / Ts)
        error('Nelson:control_system:invalidValue:prewarpFrequencyAlsoKnownCriticalFrequency', ...
          'The prewarp frequency, also known as the critical frequency, should be less than the Nyquist frequency.');
      end
    end
    sysd = c2d_bilinear(sys, beta, Ts);
    explicit = explicitForm(sys);
    stateMap = [eye(size(explicit.A, 1)) - explicit.A / beta, -explicit.B / beta];
    sysd = addFilters(sysd, inputFilters, outputFilters);
  end
  if strcmp(options.DelayModeling, 'state') && ~isempty(sysd.InternalDelay)
    sysd = delaysAsStates(sysd);
  end
  varargout{1} = sysd;
  if nargout > 1
    varargout{2} = stateMap;
  end
end
%=============================================================================
function sysd = c2d_zoh(sys, Ts)
  sys = explicitForm(sys);
  [A, B, C, D, ~, delays] = fullMatrices(sys);
  [ny, nu] = size(sys);
  count = numel(delays);
  [inputDelay, inputPart] = splitSamples(sys.InputDelay, Ts, false);
  [outputDelay, outputLead] = splitSamples([sys.OutputDelay; delays], Ts, true);
  n = size(A, 1);
  if count > 0 && any(outputLead(ny + 1:end) > 0)
    warning('Nelson:control_system:approximateDiscretization', ...
      _('The discretization is approximate because the internal delays are not multiples of the sample time.'));
  end
  late = find(inputPart > 0).';
  Cd = C;
  Dd = zeros(ny + count, nu + count);
  Dlate = zeros(ny + count, numel(late));
  [Ad, Bd] = hold(A, B, Ts);
  Blate = zeros(n, numel(late));
  for k = 1:numel(late)
    % the previous value of the input acts first, and the new one after its delay
    j = late(k);
    [~, new] = hold(A, B(:, j), Ts - inputPart(j));
    Blate(:, k) = Bd(:, j) - new;
    Bd(:, j) = new;
  end
  for i = 1:ny + count
    [transition, moved] = hold(A, B, outputLead(i));
    Cd(i, :) = C(i, :) * transition;
    Dd(i, :) = D(i, :) + C(i, :) * moved;
    for k = 1:numel(late)
      j = late(k);
      new = zeros(n, 1);
      direct = 0;
      if outputLead(i) >= inputPart(j)
        [~, new] = hold(A, B(:, j), outputLead(i) - inputPart(j));
        direct = D(i, j);
      end
      Dlate(i, k) = Dd(i, j) - C(i, :) * new - direct;
      Dd(i, j) = C(i, :) * new + direct;
    end
  end
  Bd = [Bd, Blate];
  Dd = [Dd, Dlate; zeros(numel(late), size(Dd, 2) + numel(late))];
  Cd = [Cd; zeros(numel(late), n)];
  for k = 1:numel(late)
    Dd(ny + count + k, late(k)) = 1;
  end
  if n == 0
    Ad = [];
  end
  sysd = sys;
  sysd.TsValue = Ts;
  sysd.InputDelayValue = inputDelay;
  sysd.OutputDelayValue = outputDelay(1:ny);
  sysd = withMatrices(sysd, Ad, Bd, Cd, Dd, [], [outputDelay(ny + 1:end); ones(numel(late), 1)]);
end
%=============================================================================
function [samples, part] = splitSamples(delay, Ts, isLead)
  % whole number of samples, and what is left or what is added
  samples = delay / Ts;
  nearest = round(samples);
  isWhole = abs(samples - nearest) <= 1e-10 * max(samples, 1);
  samples(isWhole) = nearest(isWhole);
  if isLead
    part = (ceil(samples) - samples) * Ts;
    samples = ceil(samples);
  else
    part = (samples - floor(samples)) * Ts;
    samples = floor(samples);
  end
end
%=============================================================================
function [Ad, Bd] = hold(A, B, duration)
  n = size(A, 1);
  if n == 0
    Ad = zeros(0, 0);
    Bd = zeros(0, size(B, 2));
    return
  end
  M = expm([A, B; zeros(size(B, 2), n + size(B, 2))] * duration);
  Ad = M(1:n, 1:n);
  Bd = M(1:n, n + 1:end);
end
%=============================================================================
function sysd = c2d_bilinear(sys, beta, Ts)
  sys = explicitForm(sys);
  [A, B, C, D, ~, delays] = fullMatrices(sys);
  if ~isempty(A)
    n = size(A, 1);
    half = eye(n) - A / beta;
    A = half \ (eye(n) + A / beta);
    C = C / half;
    D = D + C * B / beta;
    B = half \ B * (2 / beta);
  end
  sysd = sys;
  sysd.TsValue = Ts;
  sysd.InputDelayValue = round(sys.InputDelay / Ts);
  sysd.OutputDelayValue = round(sys.OutputDelay / Ts);
  sysd = withMatrices(sysd, A, B, C, D, [], round(delays / Ts));
end
%=============================================================================
function [sysd, stateMap] = c2d_foh(sys, Ts)
  % the inputs are linear between samples
  % the state is shifted by a part of the input, so that the model stays causal
  sys = explicitForm(sys);
  [A, B, C, D, ~, delays] = fullMatrices(sys);
  [ny, nu] = size(sys);
  count = numel(delays);
  n = size(A, 1);
  if n == 0
    A = zeros(0, 0);
  end
  [inputDelay, inputPart] = splitSamples(sys.InputDelay, Ts, false);
  [outputDelay, lead] = splitSamples([sys.OutputDelay; delays], Ts, true);
  inputPart = [inputPart; zeros(count, 1)];
  late = find(inputPart > 0).';
  early = find(lead > 0).';
  [Ad, before, now, after] = linearHold(A, B, D * 0, C, inputPart, Ts, Ts);
  shift = after;
  Bd = now + Ad * shift;
  Cd = zeros(ny + count, n);
  direct = zeros(ny + count, nu + count);
  previous = direct;
  next = direct;
  for i = 1:ny + count
    [transition, xBefore, xNow, xAfter, vBefore, vNow, vAfter] = linearHold(A, B, D(i, :), C, inputPart, lead(i), Ts);
    Cd(i, :) = C(i, :) * transition;
    previous(i, :) = C(i, :) * xBefore + vBefore;
    direct(i, :) = Cd(i, :) * shift + C(i, :) * xNow + vNow;
    next(i, :) = C(i, :) * xAfter + vAfter;
  end
  % channels delayed by one sample: the late inputs, then the early outputs
  added = numel(late) + numel(early);
  Bd = [Bd, before(:, late), zeros(n, numel(early))];
  Dd = [direct, previous(:, late), zeros(ny + count, numel(early))];
  Dd = [Dd; zeros(added, size(Dd, 2))];
  Cd = [Cd; zeros(added, n)];
  for k = 1:numel(late)
    Dd(ny + count + k, late(k)) = 1;
  end
  for k = 1:numel(early)
    row = ny + count + numel(late) + k;
    i = early(k);
    Cd(row, :) = Cd(i, :);
    Dd(row, :) = Dd(i, :);
    Cd(i, :) = 0;
    Dd(i, :) = 0;
    Dd(i, 1:nu + count) = next(i, :);
    Dd(i, nu + count + numel(late) + k) = 1;
    outputDelay(i) = outputDelay(i) - 1;
  end
  if n == 0
    Ad = [];
  end
  stateMap = [eye(n), -shift(:, 1:nu)];
  sysd = sys;
  sysd.TsValue = Ts;
  sysd.InputDelayValue = inputDelay;
  sysd.OutputDelayValue = outputDelay(1:ny);
  sysd = withMatrices(sysd, Ad, Bd, Cd, Dd, [], [outputDelay(ny + 1:end); ones(added, 1)]);
end
%=============================================================================
function [transition, xBefore, xNow, xAfter, vBefore, vNow, vAfter] = linearHold(A, B, D, C, inputPart, time, Ts)
  % state and direct term after some time, from the input at the samples k-1, k and k+1
  n = size(A, 1);
  m = size(B, 2);
  transition = expm(A * time);
  xBefore = zeros(n, m);
  xNow = xBefore;
  xAfter = xBefore;
  vBefore = zeros(1, m);
  vNow = vBefore;
  vAfter = vBefore;
  if n == 0
    transition = zeros(0, 0);
  end
  D = D(1, :);
  for j = 1:m
    part = inputPart(j);
    first = min(time, part);
    [step1, ramp1] = holdTerms(A, B(:, j), first, Ts);
    xBefore(:, j) = step1 * part / Ts - ramp1;
    xNow(:, j) = step1 * (1 - part / Ts) + ramp1;
    if time >= part
      rest = time - part;
      [step2, ramp2, moved] = holdTerms(A, B(:, j), rest, Ts);
      xBefore(:, j) = moved * xBefore(:, j);
      xNow(:, j) = moved * xNow(:, j) + step2 - ramp2;
      xAfter(:, j) = ramp2;
      vNow(j) = D(j) * (1 - rest / Ts);
      vAfter(j) = D(j) * rest / Ts;
    else
      vBefore(j) = D(j) * (part - time) / Ts;
      vNow(j) = D(j) * (1 - (part - time) / Ts);
    end
  end
end
%=============================================================================
function [step, ramp, moved] = holdTerms(A, b, duration, Ts)
  % responses to a unit step and to a ramp that reaches one after Ts
  n = size(A, 1);
  M = expm([A, b, zeros(n, 1); zeros(1, n + 1), 1; zeros(1, n + 2)] * duration);
  moved = M(1:n, 1:n);
  step = M(1:n, n + 1);
  ramp = M(1:n, n + 2) / Ts;
end
%=============================================================================
function sysd = c2d_impulse(sys, Ts)
  % same impulse response at the samples
  sys = explicitForm(sys);
  if ~isempty(sys.InternalDelay)
    error('Nelson:control_system:internalDelayNotSupported', ...
      'This operation is not supported for models with internal delays.');
  end
  [A, B, C] = fullMatrices(sys);
  [ny, nu] = size(sys);
  [inputDelay, inputPart] = splitSamples(sys.InputDelay, Ts, false);
  [outputDelay, lead] = splitSamples(sys.OutputDelay, Ts, true);
  D = zeros(ny, nu);
  Ad = A;
  Bd = B;
  Cd = C;
  if ~isempty(A)
    Ad = expm(A * Ts);
    for j = 1:nu
      Bd(:, j) = Ts * expm(A * (Ts - inputPart(j))) * B(:, j);
    end
    for i = 1:ny
      Cd(i, :) = C(i, :) * expm(A * lead(i));
      for j = find(inputPart.' <= lead(i))
        D(i, j) = Ts * C(i, :) * expm(A * (lead(i) - inputPart(j))) * B(:, j);
      end
    end
  end
  sysd = sys;
  sysd.TsValue = Ts;
  sysd.InputDelayValue = inputDelay;
  sysd.OutputDelayValue = outputDelay;
  sysd = withMatrices(sysd, Ad, Bd, Cd, D, [], []);
end
%=============================================================================
function sysd = fromTransferFunction(sys, Ts, method, options)
  if ~issiso(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
  end
  if ~isempty(sys.InternalDelay) && method == 'M'
    error('Nelson:control_system:internalDelayNotSupported', ...
      'This operation is not supported for models with internal delays.');
  end
  withoutDelay = sys;
  withoutDelay.InputDelayValue = 0;
  withoutDelay.OutputDelayValue = 0;
  if method == 'M'
    model = c2d(zpk(withoutDelay), Ts, 'matched');
  else
    [num, den] = lti.fitDiscreteTerm(withoutDelay, Ts, options.FitOrder);
    model = tf(num, den, Ts);
  end
  sysd = sys;
  sysd.TsValue = Ts;
  sysd.InputDelayValue = 0;
  sysd.OutputDelayValue = round(sys.OutputDelay / Ts);
  samples = sys.InputDelay / Ts;
  if options.ThiranOrder > 0
    % a single filter for the whole delay
    samples = samples + sys.OutputDelay / Ts;
    sysd.OutputDelayValue = 0;
  end
  [num, den, sysd.InputDelayValue] = lti.fractionalDelay(samples, options.ThiranOrder);
  if ~isscalar(den)
    model = model * tf(num, den, Ts);
  end
  [A, B, C, D, E] = fullMatrices(ss(model));
  sysd = withMatrices(sysd, A, B, C, D, E, []);
  sysd = clearStateText(sysd);
end
%=============================================================================
function [sys, inputFilters, outputFilters] = separateFractionalDelays(sys, Ts, order)
  % filters for the fractional delays, which are removed from the model
  inputFilters = {};
  outputFilters = {};
  if order > 0
    [sys.InputDelayValue, inputFilters] = delayFilters(sys.InputDelay, Ts, order);
    [sys.OutputDelayValue, outputFilters] = delayFilters(sys.OutputDelay, Ts, order);
  end
end
%=============================================================================
function [delays, filters] = delayFilters(delays, Ts, order)
  filters = cell(1, numel(delays));
  isFiltered = false;
  for k = 1:numel(delays)
    [num, den, rest] = lti.fractionalDelay(delays(k) / Ts, order);
    delays(k) = rest * Ts;
    filters{k} = ss(tf(num, den, Ts));
    isFiltered = isFiltered || ~isscalar(den);
  end
  if ~isFiltered
    filters = {};
  end
end
%=============================================================================
function sysd = addFilters(sysd, inputFilters, outputFilters)
  if isempty(inputFilters) && isempty(outputFilters)
    return
  end
  model = sysd;
  model.InputDelayValue = 0;
  model.OutputDelayValue = 0;
  if ~isempty(inputFilters)
    model = model * append(inputFilters{:});
  end
  if ~isempty(outputFilters)
    model = append(outputFilters{:}) * model;
  end
  [A, B, C, D, E, delays] = fullMatrices(model);
  sysd = withMatrices(sysd, A, B, C, D, E, delays);
  sysd = clearStateText(sysd);
end
%=============================================================================
function sysd = clearStateText(sysd)
  sysd.StateNameValue = {};
  sysd.StatePathValue = {};
  sysd.StateUnitValue = {};
end
%=============================================================================
