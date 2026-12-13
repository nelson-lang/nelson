%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = pade(varargin)
  % Pade approximation of time delays
  % [num, den] = pade(T, N)
  % pade(T, N)
  % sysx = pade(sys, N)
  % sysx = pade(sys, NU, NY, NINT)

  narginchk(2, 4);
  if islti(varargin{1})
    nargoutchk(0, 1);
    if (nargin ~= 2) && (nargin ~= 4)
      error('Nelson:control_system:wrongNumberOfArguments', 'Wrong number of input arguments.');
    end
    sys = varargin{1};
    if nargin == 2
      order = checkOrders(varargin{2}, 2);
      if ~isscalar(order)
        error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', 2, 'scalar');
      end
      varargout{1} = approximateModelDelays(sys, order, order, order);
    else
      NU = checkOrders(varargin{2}, 2);
      NY = checkOrders(varargin{3}, 3);
      NINT = checkOrders(varargin{4}, 4);
      varargout{1} = approximateModelDelays(sys, NU, NY, NINT);
    end
    return
  end

  narginchk(2, 2);
  nargoutchk(0, 2);
  T = varargin{1};
  N = varargin{2};
  mustBeNumeric(T, 1);
  mustBeNonempty(T, 1);
  mustBeScalarOrEmpty(T, 1);
  mustBeReal(T, 1);
  mustBeFinite(T, 1);
  mustBeNonnegative(T, 1);
  mustBeNumeric(N, 2);
  mustBeNonempty(N, 2);
  mustBeScalarOrEmpty(N, 2);
  mustBeReal(N, 2);
  mustBeFinite(N, 2);
  mustBeNonnegative(N, 2);
  mustBeInteger(N, 2);

  [numerator, denominator] = delayApproximation(double(T), double(N));
  if nargout == 0
    plotDelayApproximation(double(T), double(N), numerator, denominator);
    return
  end
  varargout{1} = numerator;
  if nargout > 1
    varargout{2} = denominator;
  end
end
%=============================================================================
function [numerator, denominator] = delayApproximation(T, N)
  % Diagonal Pade approximant of exp(-s * T), denominator is monic,
  % coefficients are in descending powers of s.
  if (T == 0) || (N == 0)
    numerator = 1;
    denominator = 1;
    return
  end
  c = zeros(1, N + 1);
  c(1) = 1;
  for k = 1:N
    c(k + 1) = c(k) * (N - k + 1) / ((2 * N - k + 1) * k);
  end
  powers = 0:N;
  ascending = c .* (T .^ powers);
  scale = ascending(N + 1);
  denominator = fliplr(ascending) / scale;
  numerator = fliplr(ascending .* ((-1) .^ powers)) / scale;
end
%=============================================================================
function orders = checkOrders(orders, position)
  if ~(isnumeric(orders) && isreal(orders))
    error('Nelson:control_system:invalidType', 'Wrong type for argument #%d: %s expected.', position, ...
      'real numeric value');
  end
  orders = double(orders);
  values = orders(~isinf(orders));
  if any(isnan(orders(:))) || any(orders(:) < 0) || any(values(:) ~= fix(values(:)))
    error('Nelson:control_system:wrongValue', 'Wrong value for argument #%d: %s expected.', position, ...
      'nonnegative integers or Inf');
  end
end
%=============================================================================
function sysx = approximateModelDelays(sys, NU, NY, NINT)
  if (sys.Ts > 0) || (sys.Ts == -1)
    error('Nelson:control_system:continuousTimeModelExpected', '%s expected.', 'Continuous-time model');
  end
  [ny, nu] = size(sys);
  inputDelay = expandDelay(sys.InputDelay, [nu, 1], 'InputDelay');
  outputDelay = expandDelay(sys.OutputDelay, [ny, 1], 'OutputDelay');
  inputOrder = expandOrders(NU, inputDelay, 2);
  outputOrder = expandOrders(NY, outputDelay, 3);

  if isa(sys, 'ss')
    internalDelay = sys.InternalDelay;
    if ~isempty(internalDelay) && any(internalDelay(:) ~= 0)
      error('Nelson:control_system:internalDelayNotSupported', ...
        'State-space models with internal delays are not supported.');
    end
    sysx = approximateStateSpaceDelays(sys, inputDelay, inputOrder, outputDelay, outputOrder);
    return
  end

  ioDelay = expandDelay(sys.IODelay, [ny, nu], 'IODelay');
  ioOrder = expandOrders(NINT, ioDelay, 4);
  isZpk = isa(sys, 'zpk');
  if isZpk
    work = tf(sys);
  else
    work = sys;
  end
  numerators = work.Numerator;
  denominators = work.Denominator;
  for i = 1:ny
    for j = 1:nu
      numerator = numerators{i, j};
      denominator = denominators{i, j};
      [numerator, denominator] = applyApproximation(numerator, denominator, inputDelay(j), inputOrder(j));
      [numerator, denominator] = applyApproximation(numerator, denominator, outputDelay(i), outputOrder(i));
      [numerator, denominator] = applyApproximation(numerator, denominator, ioDelay(i, j), ioOrder(i, j));
      numerators{i, j} = numerator;
      denominators{i, j} = denominator;
    end
  end
  sysx = tf(numerators, denominators);
  sysx.Variable = work.Variable;
  if isZpk
    sysx = zpk(sysx);
  end
  sysx = lti.copyModelMetadata(sysx, sys);
  sysx.InputDelay = remainingDelay(inputDelay, inputOrder);
  sysx.OutputDelay = remainingDelay(outputDelay, outputOrder);
  sysx.IODelay = remainingDelay(ioDelay, ioOrder);
end
%=============================================================================
function [numerator, denominator] = applyApproximation(numerator, denominator, delay, order)
  if (delay == 0) || isinf(order)
    return
  end
  [delayNumerator, delayDenominator] = delayApproximation(delay, order);
  numerator = conv(numerator, delayNumerator);
  denominator = conv(denominator, delayDenominator);
end
%=============================================================================
function delay = remainingDelay(delay, order)
  delay(~isinf(order)) = 0;
  if all(delay(:) == 0)
    delay = 0;
  end
end
%=============================================================================
function delay = expandDelay(delay, expectedSize, name)
  if isempty(delay)
    delay = zeros(expectedSize);
    return
  end
  delay = double(delay);
  if isscalar(delay)
    delay = repmat(delay, expectedSize);
    return
  end
  if isvector(delay) && (min(expectedSize) == 1) && (numel(delay) == prod(expectedSize))
    delay = reshape(delay, expectedSize);
    return
  end
  if ~isequal(size(delay), expectedSize)
    error('Nelson:control_system:wrongSize', 'Wrong size for property ''%s''.', name);
  end
end
%=============================================================================
function orders = expandOrders(orders, delay, position)
  if isempty(orders)
    if any(delay(:) ~= 0)
      error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', position, ...
        'one approximation order per delay');
    end
    orders = zeros(size(delay));
    return
  end
  if isscalar(orders)
    orders = repmat(orders, size(delay));
    return
  end
  if numel(orders) ~= numel(delay)
    error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', position, ...
      'one approximation order per delay');
  end
  orders = reshape(orders, size(delay));
end
%=============================================================================
function sysx = approximateStateSpaceDelays(sys, inputDelay, inputOrder, outputDelay, outputOrder)
  A = sys.A;
  B = sys.B;
  C = sys.C;
  D = sys.D;
  n = size(A, 1);

  % input stage: ud = Cd * xd + Dd * u
  [Ad, Bd, Cd, Dd] = delayBank(inputDelay, inputOrder);
  nd = size(Ad, 1);
  A1 = [A, B * Cd; zeros(nd, n), Ad];
  B1 = [B * Dd; Bd];
  C1 = [C, D * Cd];
  D1 = D * Dd;

  % output stage: yd = Co * xo + Do * y
  [Ao, Bo, Co, Do] = delayBank(outputDelay, outputOrder);
  no = size(Ao, 1);
  A2 = [A1, zeros(n + nd, no); Bo * C1, Ao];
  B2 = [B1; Bo * D1];
  C2 = [Do * C1, Co];
  D2 = Do * D1;

  if (nd + no) == 0
    sysx = sys;
  else
    sysx = ss(A2, B2, C2, D2);
    if ~isempty(sys.E)
      sysx.E = blkdiag(sys.E, eye(nd + no));
    end
    sysx = lti.copyModelMetadata(sysx, sys);
  end
  sysx.InputDelay = remainingDelay(inputDelay, inputOrder);
  sysx.OutputDelay = remainingDelay(outputDelay, outputOrder);
end
%=============================================================================
function [A, B, C, D] = delayBank(delay, order)
  % Block diagonal realization of the approximations of independent channels.
  channels = numel(delay);
  A = zeros(0, 0);
  B = zeros(0, channels);
  C = zeros(channels, 0);
  D = eye(channels);
  for k = 1:channels
    if (delay(k) == 0) || isinf(order(k)) || (order(k) == 0)
      continue
    end
    [numerator, denominator] = delayApproximation(delay(k), order(k));
    [Ak, Bk, Ck, Dk] = controllerForm(numerator, denominator);
    nk = size(Ak, 1);
    n = size(A, 1);
    A = [A, zeros(n, nk); zeros(nk, n), Ak];
    Bnew = zeros(nk, channels);
    Bnew(:, k) = Bk;
    B = [B; Bnew];
    Cnew = zeros(channels, nk);
    Cnew(k, :) = Ck;
    C = [C, Cnew];
    D(k, k) = Dk;
  end
end
%=============================================================================
function [A, B, C, D] = controllerForm(numerator, denominator)
  % Controller canonical form of numerator / denominator (monic, same length).
  n = length(denominator) - 1;
  D = numerator(1);
  A = [-denominator(2:end); eye(n - 1, n)];
  B = [1; zeros(n - 1, 1)];
  C = numerator(2:end) - D * denominator(2:end);
end
%=============================================================================
function plotDelayApproximation(T, N, numerator, denominator)
  if T > 0
    tFinal = 2 * T;
    wMin = 0.1 / T;
    wMax = 10 * max(1, N) / T;
  else
    tFinal = 1;
    wMin = 0.1;
    wMax = 100;
  end
  t = linspace(0, tFinal, 501).';
  if isscalar(denominator)
    y = ones(size(t)) * (numerator / denominator);
  else
    y = step(tf(numerator, denominator), t);
  end
  w = logspace(log10(wMin), log10(wMax), 400);
  s = 1i * w;
  response = polyval(numerator, s) ./ polyval(denominator, s);
  phaseApproximation = unwrap(angle(response)) * 180 / pi;
  phaseDelay = -w * T * 180 / pi;

  subplot(2, 1, 1);
  plot(t, y, 'b-', [0, T, T, tFinal], [0, 0, 1, 1], 'r--');
  title(sprintf(_('Step response of the Pade approximation of order %d'), N));
  xlabel(_('Time (seconds)'));
  ylabel(_('Amplitude'));
  legend(_('Pade approximation'), _('Pure delay'), 'Location', 'southeast');
  subplot(2, 1, 2);
  semilogx(w, phaseApproximation, 'b-', w, phaseDelay, 'r--');
  title(_('Phase response'));
  xlabel(_('Frequency (rad/s)'));
  ylabel(_('Phase (deg)'));
end
%=============================================================================
