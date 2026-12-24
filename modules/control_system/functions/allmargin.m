%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = allmargin(varargin)
  % gain, phase and delay margins, and stability of the closed loop
  % S = allmargin(L)
  % S = allmargin(mag, phase, w)
  % S = allmargin(mag, phase, w, Ts)
  nargoutchk(0, 1);
  if nargin == 3 || nargin == 4
    res = marginsFromData(varargin{:});
    return
  end
  narginchk(1, 1);
  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  if nmodels(sys) > 1
    res = lti.collectModels(sys, @allmargin);
    return
  end
  [ny, nu] = size(sys);
  if ny ~= nu
    error('Nelson:control_system:squareModel', 'The model must have as many inputs as outputs.');
  end
  res = marginsOfLoop(loopModel(sys, 1));
  for k = 2:ny
    res(k, 1) = marginsOfLoop(loopModel(sys, k));
  end
end
%=============================================================================
function loop = loopModel(sys, k)
  % loop number k, the others being closed
  loop = sys;
  others = setdiff(1:size(sys, 1), k);
  if ~isempty(others)
    if ~isa(sys, 'frd')
      sys = ss(sys);
    end
    loop = feedback(sys, eye(numel(others)), others, others);
    loop = loop(k, k);
  end
end
%=============================================================================
function res = marginsOfLoop(sys)
  Ts = abs(sys.Ts);
  if isa(sys, 'frd')
    [mag, phase, w] = bode(sys);
    res = marginsFromData(mag, phase, w, Ts);
    return
  end
  if hasInternalDelay(sys) && Ts == 0
    res = marginsFromResponse(@(w) reshape(freqresp(sys, w), size(w)), logspace(-3, 3, 2000));
    return
  end
  if Ts > 0
    sys = absorbDelay(sys);
  end
  delay = sum(sys.InputDelay) + sum(sys.OutputDelay);
  if ~isa(sys, 'ss')
    delay = delay + sys.IODelay;
  end
  model = tf(lti.undelayed(sys));
  if any(strcmp(model.Variable, {'z^-1', 'q^-1'}))
    model.Variable = 'z';
  end
  num = trimZeros(model.Numerator{1});
  den = trimZeros(model.Denominator{1});
  if isequal(num, 0)
    res = marginsStruct([], [], [], [], [], [], 1);
    return
  end
  if Ts > 0
    PMF = unitGainDiscrete(num, den, Ts);
    [GM, GMF] = realAxisDiscrete(num, den, Ts);
    response = polyval(num, exp(1i * PMF * Ts)) ./ polyval(den, exp(1i * PMF * Ts));
  else
    PMF = unitGainContinuous(num, den);
    if delay > 0
      [GM, GMF] = realAxisWithDelay(num, den, delay);
    else
      [GM, GMF] = realAxisContinuous(num, den);
    end
    response = polyval(num, 1i * PMF) ./ polyval(den, 1i * PMF) .* exp(-1i * PMF * delay);
    response(isinf(PMF)) = num(1) / den(1);
  end
  [PM, DM] = phaseMargins(response, PMF, Ts, delay);
  DMF = PMF;
  highGain = 0;
  if numel(num) == numel(den)
    highGain = abs(num(1) / den(1));
  elseif numel(num) > numel(den)
    highGain = Inf;
  end
  isStable = isLoopStable(num, den, Ts, delay, PMF, highGain);
  if Ts == 0
    if highGain >= 1 && ~any(isinf(PMF)) && delay == 0 && ~any(DM == 0)
      DM(end + 1) = 0;
      DMF(end + 1) = Inf;
    end
  elseif isStable && ~isStableRoots(sumPolynomials([den, 0], num), Ts)
    % one more sample makes the closed loop unstable
    DM(end + 1) = 1;
    if highGain >= 1
      DMF(end + 1) = Inf;
    else
      DMF(end + 1) = pi / Ts;
    end
  end
  res = marginsStruct(GM, GMF, PM, PMF, DM, DMF, double(isStable));
end
%=============================================================================
function w = unitGainContinuous(num, den)
  % frequencies where the gain is one, 0 when it is always one
  if isscalar(num) && isscalar(den) && num == -den
    w = NaN;
    return
  end
  difference = sumPolynomials(squaredGain(num), -squaredGain(den));
  if max(abs(difference)) <= 1e-12 * max(abs(squaredGain(den)))
    w = 0;
    return
  end
  isUnitAtInfinity = numel(num) == numel(den) && abs(difference(1)) <= 1e-12 * den(1) ^ 2;
  w = positiveRoots(difference);
  if abs(num(end) ^ 2 - den(end) ^ 2) <= 1e-10 * den(end) ^ 2
    w = [0, w(w > 0)];
  end
  if isUnitAtInfinity
    w = [w, Inf];
  end
end
%=============================================================================
function p = squaredGain(p)
  % |p(jw)|^2 as a polynomial of w
  p = real(conv(onAxis(p), conj(onAxis(p))));
end
%=============================================================================
function p = onAxis(p)
  % p(jw) as a polynomial of w
  p = p .* (1i) .^ (numel(p) - 1:-1:0);
end
%=============================================================================
function w = positiveRoots(p)
  p(abs(p) <= 1e-14 * max(abs(p))) = 0;
  w = roots(trimZeros(p));
  w = real(w(abs(imag(w)) <= 1e-7 * abs(w) & real(w) >= 0));
  w = mergeClose(w);
end
%=============================================================================
function w = mergeClose(w)
  w = sort(reshape(w, 1, []));
  if numel(w) > 1
    w([false, diff(w) <= 1e-6 * w(2:end)]) = [];
  end
end
%=============================================================================
function [GM, w] = realAxisContinuous(num, den)
  % frequencies where the phase is -180 degrees
  product = conv(onAxis(num), conj(onAxis(den)));
  if max(abs(imag(product))) <= 1e-13 * max(abs(product))
    w = 1;
    response = real(polyval(num, 1i) / polyval(den, 1i));
    GM = 1 / abs(response);
    keep = response < 0;
    w = w(keep);
    GM = GM(keep);
    return
  end
  w = positiveRoots(imag(product));
  w = w(w > 0);
  w = dropFrequencies(w, [onAxisFrequencies(num), onAxisFrequencies(den)]);
  response = polyval(num, 1i * w) ./ polyval(den, 1i * w);
  isNegative = real(response) < 0;
  w = w(isNegative);
  GM = 1 ./ abs(response(isNegative));
  % the phase jumps by 180 degrees at the poles and zeros of the axis
  jumps = {axisJumps(num, num, den, 1), axisJumps(den, num, den, -1)};
  [w, order] = sort([w, jumps{:}]);
  GM = [GM, Inf(size(jumps{1})), zeros(size(jumps{2}))];
  GM = GM(order);
  [gain, isFound] = lowFrequencyMargin(num, den, true);
  if isFound
    w = [0, w];
    GM = [gain, GM];
  end
  degree = numel(den) - numel(num);
  if isNegativeReal(num(1) / den(1) * (1i) ^ (-degree))
    gain = Inf;
    if degree == 0
      gain = abs(den(1) / num(1));
    elseif degree < 0
      gain = 0;
    end
    w = [w, Inf];
    GM = [GM, gain];
  end
end
%=============================================================================
function w = axisJumps(p, num, den, direction)
  % roots of p on the axis where the phase goes through -180 degrees
  w = onAxisFrequencies(p);
  before = 1i * w * (1 - 1e-6);
  phase = angle(-polyval(num, before) ./ polyval(den, before));
  w = w(phase * direction < -1e-4 & phase * direction > -pi + 1e-4);
end
%=============================================================================
function w = onAxisFrequencies(p)
  % positive frequencies of the roots of p that lie on the imaginary axis
  values = roots(p);
  w = imag(values(abs(real(values)) <= 1e-8 * abs(values) & imag(values) > 0));
  w = mergeClose(w);
end
%=============================================================================
function w = dropFrequencies(w, reference)
  % remove the frequencies of w that match one of the reference frequencies
  for r = reference
    w = w(abs(w - r) > 1e-6 * r);
  end
end
%=============================================================================
function res = isNegativeReal(direction)
  res = real(direction) < 0 && abs(imag(direction)) < 1e-10 * abs(direction);
end
%=============================================================================
function [gain, isFound] = lowFrequencyMargin(num, den, isIntegratorAllowed)
  lastNum = find(num ~= 0, 1, 'last');
  lastDen = find(den ~= 0, 1, 'last');
  type = (numel(den) - lastDen) - (numel(num) - lastNum);
  gain = 0;
  isFound = isNegativeReal(num(lastNum) / den(lastDen) * (1i) ^ (-type));
  if type == 0
    gain = abs(den(lastDen) / num(lastNum));
  elseif type < 0
    gain = Inf;
  else
    isFound = isFound && isIntegratorAllowed;
  end
end
%=============================================================================
function [GM, w] = realAxisWithDelay(num, den, delay)
  % the phase goes through -180 degrees an infinite number of times
  corners = abs([roots(num); roots(den)]);
  corners = corners(corners > 0);
  if isempty(corners)
    corners = 1;
  end
  limit = 100 * max(corners);
  last = limit + 3 * pi / delay;
  grid = [logspace(log10(min(corners)) - 3, log10(last), 1000), 0:pi / (8 * delay):min(last, 400 * pi / delay)];
  grid = unique(grid(grid > 0));
  response = @(w) polyval(num, 1i * w) ./ polyval(den, 1i * w) .* exp(-1i * w * delay);
  w = crossings(@(w) imag(response(w)), grid);
  value = response(w);
  w = w(real(value) < 0);
  count = min([nnz(w <= limit) + 1, numel(w), 20]);
  w = w(1:count);
  GM = 1 ./ abs(response(w));
  [gain, isFound] = lowFrequencyMargin(num, den, true);
  if isFound
    w = [0, w];
    GM = [gain, GM];
  end
end
%=============================================================================
function w = crossings(fcn, grid)
  % zeros of a function between the points of a grid
  values = fcn(grid);
  k = find(values(1:end - 1) .* values(2:end) < 0);
  low = grid(k);
  high = grid(k + 1);
  lowValue = values(k);
  for iteration = 1:60
    middle = (low + high) / 2;
    value = fcn(middle);
    isSame = value .* lowValue > 0;
    low(isSame) = middle(isSame);
    high(~isSame) = middle(~isSame);
  end
  w = (low + high) / 2;
end
%=============================================================================
function res = marginsFromResponse(response, grid)
  GMF = crossings(@(w) imag(response(w)), grid);
  value = response(GMF);
  isMargin = real(value) < 0;
  GMF = GMF(isMargin);
  GM = 1 ./ abs(value(isMargin));
  PMF = crossings(@(w) abs(response(w)) - 1, grid);
  [PM, DM] = phaseMargins(response(PMF), PMF, 0, 0);
  res = marginsStruct(GM, GMF, PM, PMF, DM, PMF, NaN);
end
%=============================================================================
function [a, b] = reversedPair(num, den)
  % same length, so that the value at 1/z has the reversed coefficients
  n = max(numel(num), numel(den));
  a = [zeros(1, n - numel(num)), num];
  b = [zeros(1, n - numel(den)), den];
end
%=============================================================================
function w = unitGainDiscrete(num, den, Ts)
  [a, b] = reversedPair(num, den);
  difference = conv(a, fliplr(a)) - conv(b, fliplr(b));
  if max(abs(difference)) <= 1e-12 * max(abs(b)) ^ 2
    w = 0;
    return
  end
  w = unitCircleAngles(difference) / Ts;
  w = w(w > 1e-5 / Ts);
  if abs(sum(a) ^ 2 - sum(b) ^ 2) <= 1e-10 * sum(b) ^ 2 && sum(b) ~= 0
    w = [0, w];
  end
end
%=============================================================================
function angles = unitCircleAngles(p)
  p(abs(p) <= 1e-14 * max(abs(p))) = 0;
  z = roots(trimZeros(p));
  angles = angle(z(abs(abs(z) - 1) < 1e-6 & imag(z) >= 0));
  angles = mergeClose(abs(angles));
end
%=============================================================================
function [GM, w] = realAxisDiscrete(num, den, Ts)
  [a, b] = reversedPair(num, den);
  difference = conv(a, fliplr(b)) - conv(b, fliplr(a));
  if max(abs(difference)) <= 1e-13 * max(abs(a)) * max(abs(b))
    angles = 0;
  else
    angles = unitCircleAngles(difference);
    angles = [0, angles(angles > 1e-5 & angles < pi - 1e-5), pi];
  end
  z = exp(1i * angles);
  z(angles == pi) = -1;
  numerator = polyval(a, z);
  denominator = polyval(b, z);
  isNegative = real(numerator .* conj(denominator)) < 0;
  GM = abs(denominator(isNegative) ./ numerator(isNegative));
  w = angles(isNegative) / Ts;
end
%=============================================================================
function res = marginsFromData(mag, phase, w, Ts)
  if ~isnumeric(mag) || ~isnumeric(phase) || ~isnumeric(w)
    error('Nelson:control_system:invalidType', '%s expected.', 'numeric');
  end
  if numel(mag) ~= numel(w) || numel(phase) ~= numel(w)
    error('Nelson:control_system:invalidSize', '%s', 'mag, phase and w must have the same number of elements.');
  end
  if nargin < 4
    Ts = 0;
  end
  [w, order] = sort(reshape(w, 1, []));
  x = log(w);
  gain = log(reshape(mag(order), 1, []));
  phase = reshape(phase(order), 1, []);
  [PMF, phases] = interpolatedCrossings(x, gain, phase);
  [PM, DM] = phaseMargins(exp(1i * phases * pi / 180), PMF, Ts, 0);
  GM = [];
  GMF = [];
  for level = -180 + 360 * (floor((min(phase) + 180) / 360):ceil((max(phase) + 180) / 360))
    [frequencies, gains] = interpolatedCrossings(x, phase - level, gain);
    GMF = [GMF, frequencies];
    GM = [GM, exp(-gains)];
  end
  [GMF, order] = sort(GMF);
  res = marginsStruct(GM(order), GMF, PM, PMF, DM, PMF, NaN);
end
%=============================================================================
function [w, values] = interpolatedCrossings(x, level, values)
  k = find(level(1:end - 1) .* level(2:end) < 0 | level(1:end - 1) == 0);
  ratio = level(k) ./ (level(k) - level(k + 1));
  w = exp(x(k) + ratio .* (x(k + 1) - x(k)));
  values = values(k) + ratio .* (values(k + 1) - values(k));
end
%=============================================================================
function res = marginsStruct(GM, GMF, PM, PMF, DM, DMF, isStable)
  row = @(x) reshape(x, 1, []);
  res = struct('GainMargin', row(GM), 'GMFrequency', row(GMF), 'PhaseMargin', row(PM), ...
    'PMFrequency', row(PMF), 'DelayMargin', row(DM), 'DMFrequency', row(DMF), 'Stable', isStable);
end
%=============================================================================
function [PM, DM] = phaseMargins(response, w, Ts, delay)
  % phase margins in [-180, 180[, delay margins in seconds or in samples
  angles = angle(-response);
  angles(angles > pi - 1e-10) = -pi;
  angles(abs(angles) < 1e-12) = 0;
  PM = angles * 180 / pi;
  step = max(Ts, Ts == 0);
  DM = angles ./ w;
  tooEarly = DM < -delay;
  DM(tooEarly) = (angles(tooEarly) + 2 * pi) ./ w(tooEarly);
  DM(angles == 0 | isnan(w)) = 0;
  DM = DM / step;
end
%=============================================================================
function p = trimZeros(p)
  first = find(p ~= 0, 1);
  if isempty(first)
    p = 0;
  else
    p = p(first:end);
  end
end
%=============================================================================
function p = sumPolynomials(a, b)
  n = max(numel(a), numel(b));
  p = [zeros(1, n - numel(a)), a] + [zeros(1, n - numel(b)), b];
end
%=============================================================================
function isStable = isStableRoots(p, Ts)
  p = trimZeros(p);
  poles = roots(p);
  if Ts > 0
    isStable = all(abs(poles) < 1 - 1e-10);
  else
    isStable = all(real(poles) < 0);
  end
  isStable = isStable && ~isequal(p, 0);
end
%=============================================================================
function isStable = isLoopStable(num, den, Ts, delay, crossingW, highGain)
  closed = sumPolynomials(num, den);
  if delay == 0 || Ts > 0
    isStable = isStableRoots(closed, Ts);
    return
  end
  isStable = highGain < 1;
  if ~isStable
    return
  end
  % the roots cross the axis when the delay increases from zero
  unstable = nnz(real(roots(trimZeros(closed))) >= 0);
  for w = crossingW(crossingW > 0 & ~isinf(crossingW))
    x = 1i * w;
    first = mod(angle(-polyval(num, x) / polyval(den, x)), 2 * pi) / w;
    if first <= delay
      crossings = floor((delay - first) * w / (2 * pi)) + 1;
      slope = abs(polyval(num, x * (1 + 1e-6)) / polyval(den, x * (1 + 1e-6))) - ...
        abs(polyval(num, x * (1 - 1e-6)) / polyval(den, x * (1 - 1e-6)));
      unstable = unstable - 2 * sign(slope) * crossings;
    end
  end
  isStable = unstable == 0;
end
%=============================================================================
