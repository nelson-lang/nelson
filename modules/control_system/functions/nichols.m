%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = nichols(varargin)
  % Nichols chart of frequency response
  % nichols(sys)
  % nichols(sys1, sys2, ..., sysN)
  % nichols(sys1, LineSpec1, ..., sysN, LineSpecN)
  % nichols(..., w)
  % [mag, phase, wout] = nichols(sys)
  % [mag, phase, wout] = nichols(sys, w)
  % mag is in absolute units, phase in degrees, wout in rad/TimeUnit.

  nargoutchk(0, 3);
  if nargin < 1
    error('Nelson:minrhs', 'Not enough input arguments.');
  end

  [systems, lineSpecs, w] = parseArguments(varargin);

  if nargout > 0
    if numel(systems) ~= 1
      error('Nelson:control_system:singleModelExpected', ...
        'Only one model is allowed when output arguments are requested.');
    end
    [mag, phase, wout] = frequencyResponse(systems{1}, w);
    varargout{1} = mag;
    if nargout > 1
      varargout{2} = phase;
    end
    if nargout > 2
      varargout{3} = wout;
    end
    return
  end

  responses = cell(1, numel(systems));
  for k = 1:numel(systems)
    [mag, phase] = frequencyResponse(systems{k}, w);
    responses{k} = {mag, phase};
  end
  plotNichols(responses, lineSpecs);
end
%=============================================================================
function [systems, lineSpecs, w] = parseArguments(args)
  systems = {};
  lineSpecs = {};
  w = [];
  nbArgs = numel(args);
  for k = 1:nbArgs
    value = args{k};
    if isstring(value) && isscalar(value)
      value = char(value);
    end
    if islti(value)
      systems{end + 1} = value;
      lineSpecs{end + 1} = '';
    elseif ischar(value)
      if isempty(systems) || ~isempty(lineSpecs{end}) || ~isValidLineSpec(value)
        error('Nelson:control_system:invalidLineSpec', 'invalid line specification.');
      end
      lineSpecs{end} = value;
    elseif (k == nbArgs) && ~isempty(systems)
      w = value;
    else
      error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
    end
  end
  if isempty(systems)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
end
%=============================================================================
function res = isValidLineSpec(value)
  res = isrow(value);
  if res && ismodule('graphics')
    [~, ~, ~, msg] = colstyle(value);
    res = isempty(msg);
  end
end
%=============================================================================
function [mag, phase, wout] = frequencyResponse(sys, w)
  Ts = sys.Ts;
  isDiscrete = (Ts > 0) || (Ts == -1);
  if Ts > 0
    period = Ts;
  else
    period = 1;
  end

  if isa(sys, 'ss')
    work = sys;
    isStateSpace = true;
    [ny, nu] = size(sys.D);
  else
    work = tf(sys);
    isStateSpace = false;
    numerators = work.Numerator;
    denominators = work.Denominator;
    [ny, nu] = size(numerators);
  end

  wout = frequencyGrid(w, work, isStateSpace, isDiscrete, period);
  nw = numel(wout);
  if isDiscrete
    s = exp(1i * wout * period);
  else
    s = 1i * wout;
  end

  H = zeros(ny, nu, nw);
  if isStateSpace
    A = work.A;
    B = work.B;
    C = work.C;
    D = work.D;
    n = size(A, 1);
    E = work.E;
    if isempty(E)
      E = eye(n);
    end
    for k = 1:nw
      if n == 0
        H(:, :, k) = D;
      else
        H(:, :, k) = C * ((s(k) * E - A) \ B) + D;
      end
    end
  else
    for i = 1:ny
      for j = 1:nu
        H(i, j, :) = reshape(polyval(numerators{i, j}, s) ./ polyval(denominators{i, j}, s), 1, 1, []);
      end
    end
  end

  delay = totalDelay(sys, ny, nu);
  if any(delay(:) ~= 0)
    for i = 1:ny
      for j = 1:nu
        if delay(i, j) ~= 0
          if isDiscrete
            factor = s .^ (-delay(i, j));
          else
            factor = exp(-s * delay(i, j));
          end
          H(i, j, :) = reshape(reshape(H(i, j, :), [], 1) .* factor, 1, 1, []);
        end
      end
    end
  end

  mag = abs(H);
  phase = zeros(ny, nu, nw);
  for i = 1:ny
    for j = 1:nu
      response = reshape(H(i, j, :), [], 1);
      phase(i, j, :) = unwrap(angle(response)) * 180 / pi;
    end
  end
end
%=============================================================================
function delay = totalDelay(sys, ny, nu)
  delay = zeros(ny, nu);
  delay = delay + expandDelay(sys.InputDelay, [1, nu]);
  delay = delay + expandDelay(sys.OutputDelay, [ny, 1]);
  if ~isa(sys, 'ss')
    delay = delay + expandDelay(sys.IODelay, [ny, nu]);
  end
end
%=============================================================================
function delay = expandDelay(delay, expectedSize)
  if isempty(delay)
    delay = 0;
    return
  end
  delay = double(delay);
  if isscalar(delay)
    return
  end
  if numel(delay) ~= prod(expectedSize)
    error('Nelson:control_system:wrongSize', 'Wrong size for the delays of the model.');
  end
  delay = reshape(delay, expectedSize);
end
%=============================================================================
function w = frequencyGrid(w, sys, isStateSpace, isDiscrete, period)
  nbPoints = 500;
  if iscell(w)
    if (numel(w) ~= 2) || ~isPositiveScalar(w{1}) || ~isPositiveScalar(w{2}) || (w{1} >= w{2})
      error('Nelson:control_system:invalidFrequencyInterval', ...
        '%s frequency interval must be specified as {wmin, wmax} real.', '');
    end
    w = logspace(log10(double(w{1})), log10(double(w{2})), nbPoints).';
    return
  end
  if ~isempty(w)
    if ~(isnumeric(w) && isvector(w) && isreal(w)) || any(w < 0) || any(~isfinite(w))
      error('Nelson:control_system:invalidFrequencyInterval', ...
        '%s frequency interval must be specified as {wmin, wmax} real.', '');
    end
    w = double(w(:));
    return
  end

  % automatic grid: one decade around the natural frequencies of the dynamics
  dynamics = systemDynamics(sys, isStateSpace);
  if isDiscrete
    dynamics = dynamics(dynamics ~= 0);
    dynamics = log(dynamics) / period;
  end
  frequencies = abs(dynamics);
  frequencies = frequencies(isfinite(frequencies) & (frequencies > 0));
  nyquistFrequency = pi / period;
  if isDiscrete
    frequencies = frequencies(frequencies < nyquistFrequency);
  end
  if isempty(frequencies)
    if isDiscrete
      wMin = nyquistFrequency / 1000;
    else
      wMin = 0.1;
    end
    wMax = 100 * wMin;
  else
    wMin = 10 ^ (floor(log10(min(frequencies))) - 1);
    wMax = 10 ^ (ceil(log10(max(frequencies))) + 1);
  end
  if isDiscrete
    wMax = nyquistFrequency;
    if wMin >= wMax
      wMin = wMax / 1000;
    end
  end
  w = logspace(log10(wMin), log10(wMax), nbPoints).';
  % refine around lightly damped modes so that resonances are not missed
  zeta = abs(real(dynamics)) ./ max(abs(dynamics), realmin);
  resonant = abs(dynamics(zeta < 0.5 & abs(dynamics) > 0));
  extra = [];
  for k = 1:numel(resonant)
    extra = [extra; resonant(k) * (1 + linspace(-0.2, 0.2, 21).')];
  end
  extra = extra((extra > wMin) & (extra < wMax));
  w = unique([w; extra]);
end
%=============================================================================
function res = isPositiveScalar(value)
  res = isnumeric(value) && isscalar(value) && isreal(value) && isfinite(value) && (value > 0);
end
%=============================================================================
function values = systemDynamics(sys, isStateSpace)
  % poles and zeros that shape the frequency response
  values = [];
  if isStateSpace
    if ~isempty(sys.A)
      if isempty(sys.E)
        values = eig(sys.A);
      else
        values = eig(sys.A, sys.E);
      end
    end
    return
  end
  numerators = sys.Numerator;
  denominators = sys.Denominator;
  for k = 1:numel(numerators)
    values = [values; reshape(roots(numerators{k}), [], 1); reshape(roots(denominators{k}), [], 1)];
  end
end
%=============================================================================
function plotNichols(responses, lineSpecs)
  [ny, nu, ~] = size(responses{1}{1});
  for k = 2:numel(responses)
    [nyk, nuk, ~] = size(responses{k}{1});
    if (nyk ~= ny) || (nuk ~= nu)
      error('Nelson:control_system:sizeMismatch', 'All models must have the same number of inputs and outputs.');
    end
  end
  isSiso = (ny == 1) && (nu == 1);
  for i = 1:ny
    for j = 1:nu
      if isSiso
        ax = newplot();
      else
        ax = subplot(ny, nu, (i - 1) * nu + j);
      end
      wasHeld = ishold(ax);
      for k = 1:numel(responses)
        gain = 20 * log10(reshape(responses{k}{1}(i, j, :), [], 1));
        phase = reshape(responses{k}{2}(i, j, :), [], 1);
        if isempty(lineSpecs{k})
          plot(ax, phase, gain);
        else
          plot(ax, phase, gain, lineSpecs{k});
        end
        hold(ax, 'on');
      end
      if ~wasHeld
        hold(ax, 'off');
      end
      if i == 1 && j == 1
        title(ax, _('Nichols Chart'));
      end
      if i == ny
        xlabel(ax, _('Open-Loop Phase (deg)'));
      end
      if j == 1
        ylabel(ax, _('Open-Loop Gain (dB)'));
      end
    end
  end
end
%=============================================================================
