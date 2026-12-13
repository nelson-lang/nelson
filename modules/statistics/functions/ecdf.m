%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [f, x, flo, fup] = ecdf(y, varargin)
  narginchk(1, Inf);
  nargoutchk(0, 4);
  parent = [];
  if isAxesHandleLocal(y)
    if isempty(varargin)
      error('Nelson:statistics:yRealNumericVectorTwo', 'Y must be a real numeric vector or two-column matrix.');
    end
    parent = y;
    y = varargin{1};
    varargin = varargin(2:end);
  end
  opts = parseOptionsLocal(varargin);
  data = prepareDataLocal(y, opts);
  if data.isInterval && nargout > 2
    error('Nelson:statistics:noBoundsIntervalCensored', ...
      'Confidence bounds are not available for interval-censored data.');
  end
  if data.isInterval
    [values, points] = intervalEcdfLocal(data, opts);
    lowBound = [];
    upBound = [];
  else
    [values, points, lowBound, upBound] = vectorEcdfLocal(data, opts);
  end
  if nargout == 0
    % a call without outputs only plots: the outputs stay unset, so no ans is displayed
    plotEcdfLocal(parent, points, values, lowBound, upBound, opts);
    return;
  end
  f = values;
  x = points;
  flo = lowBound;
  fup = upBound;
end
%=============================================================================
function tf = isAxesHandleLocal(value)
  tf = false;
  if ~(isscalar(value) && exist('isgraphics') ~= 0)
    return
  end
  tf = isgraphics(value, 'axes') || isgraphics(value, 'hggroup');
end
%=============================================================================
function opts = parseOptionsLocal(args)
  opts = struct('Function', 'cdf', 'Censoring', [], 'Frequency', [], 'Alpha', 0.05, 'Bounds', 'off', ...
    'IterationLimit', 1000, 'Tolerance', 1e-7, 'ICMFrequency', 10);
  names = {'Function', 'Censoring', 'Frequency', 'Alpha', 'Bounds', 'IterationLimit', 'Tolerance', 'ICMFrequency'};
  k = 1;
  while k <= length(args)
    if k == length(args)
      error('Nelson:statistics:nameValueArgumentFollowedValue', 'Name-value argument must be followed by a value.');
    end
    name = matchNameLocal(args{k}, names);
    value = args{k + 1};
    switch name
      case 'Function'
        opts.Function = matchFunctionLocal(value);
      case 'Bounds'
        opts.Bounds = matchBoundsLocal(value);
      otherwise
        opts.(name) = value;
    end
    k = k + 2;
  end
  alpha = opts.Alpha;
  if ~(isnumeric(alpha) && isreal(alpha) && isscalar(alpha) && alpha > 0 && alpha < 1)
    error('Nelson:statistics:alphaScalarBetween01', 'Alpha must be a scalar between 0 and 1.');
  end
  opts.Alpha = double(alpha);
  limit = opts.IterationLimit;
  if ~(isnumeric(limit) && isreal(limit) && isscalar(limit) && limit > 0 && limit == fix(limit))
    error('Nelson:statistics:mustBePositiveInteger', '%s must be a positive integer scalar.', 'IterationLimit');
  end
  tolerance = opts.Tolerance;
  if ~(isnumeric(tolerance) && isreal(tolerance) && isscalar(tolerance) && tolerance > 0)
    error('Nelson:statistics:mustBePositive', '%s must be a positive scalar.', 'Tolerance');
  end
  frequency = opts.ICMFrequency;
  if ~(isnumeric(frequency) && isreal(frequency) && isscalar(frequency) && frequency >= 0 ...
      && frequency == fix(frequency))
    error('Nelson:statistics:mustBeNonnegativeInteger', '%s must be a nonnegative integer scalar.', 'ICMFrequency');
  end
  opts.IterationLimit = double(limit);
  opts.Tolerance = double(tolerance);
  opts.ICMFrequency = double(frequency);
end
%=============================================================================
function name = matchNameLocal(value, names)
  if ~((ischar(value) && isrow(value)) || (isstring(value) && isscalar(value)))
    error('Nelson:statistics:unknownOption', 'Unknown option.');
  end
  value = char(value);
  exact = strcmpi(value, names);
  if any(exact)
    name = names{exact};
    return
  end
  matches = find(strncmpi(value, names, length(value)));
  if isempty(value) || isempty(matches)
    error('Nelson:statistics:unknownOption', 'Unknown option.');
  end
  if numel(matches) > 1
    error('Nelson:statistics:ambiguousNameValue', 'Ambiguous name-value argument name.');
  end
  name = names{matches};
end
%=============================================================================
function name = matchFunctionLocal(value)
  choices = {'cdf', 'survivor', 'cumulative hazard', 'cumhazard'};
  canonical = {'cdf', 'survivor', 'cumhazard', 'cumhazard'};
  if ~((ischar(value) && isrow(value)) || (isstring(value) && isscalar(value)))
    error('Nelson:statistics:unsupportedFunctionType', 'Unsupported %s.', 'function type');
  end
  value = char(value);
  matches = find(strncmpi(value, choices, length(value)));
  exact = find(strcmpi(value, choices));
  if ~isempty(exact)
    matches = exact;
  end
  if isempty(value) || isempty(matches)
    error('Nelson:statistics:unsupportedFunctionType', 'Unsupported %s.', 'function type');
  end
  % a prefix shared by several choices selects the cumulative hazard, the last one
  name = canonical{matches(end)};
end
%=============================================================================
function value = matchBoundsLocal(value)
  if ~((ischar(value) && isrow(value)) || (isstring(value) && isscalar(value)))
    error('Nelson:statistics:boundsOff', 'Bounds must be ''on'' or ''off''.');
  end
  value = lower(char(value));
  if ~any(strcmp(value, {'on', 'off'}))
    error('Nelson:statistics:boundsOff', 'Bounds must be ''on'' or ''off''.');
  end
end
%=============================================================================
function data = prepareDataLocal(y, opts)
  if ~(isa(y, 'double') || isa(y, 'single'))
    error('Nelson:statistics:yDoubleOrSingle', 'Y must be of class double or single.');
  end
  if ~isreal(y) || issparse(y)
    error('Nelson:statistics:yRealNumericVectorTwo', 'Y must be a real numeric vector or two-column matrix.');
  end
  data.isInterval = ismatrix(y) && size(y, 2) == 2 && size(y, 1) > 1;
  if ~(data.isInterval || (isvector(y) && ~isempty(y)))
    error('Nelson:statistics:yRealNumericVectorTwo', 'Y must be a real numeric vector or two-column matrix.');
  end
  data.outputClass = class(y);
  if data.isInterval
    count = size(y, 1);
  else
    count = numel(y);
  end
  censoring = zeros(count, 1);
  if ~isempty(opts.Censoring) && ~data.isInterval
    censoring = opts.Censoring;
    if ~((isnumeric(censoring) || islogical(censoring)) && isreal(censoring) && numel(censoring) == count)
      error('Nelson:statistics:mustMatchY', '%s must match Y.', 'Censoring and frequency');
    end
    censoring = double(censoring(:));
  end
  frequency = ones(count, 1);
  if ~isempty(opts.Frequency)
    frequency = opts.Frequency;
    if ~((isnumeric(frequency) || islogical(frequency)) && isreal(frequency) && numel(frequency) == count)
      error('Nelson:statistics:mustMatchY', '%s must match Y.', 'Censoring and frequency');
    end
    frequency = double(frequency(:));
    if any(frequency < 0)
      error('Nelson:statistics:frequencyNonnegative', 'Frequency must contain nonnegative values.');
    end
  end
  if data.isInterval
    left = y(:, 1);
    right = y(:, 2);
    missing = isnan(left) | isnan(right) | isnan(frequency);
  else
    left = y(:);
    right = left;
    missing = isnan(left) | isnan(censoring) | isnan(frequency);
  end
  left(missing) = [];
  right(missing) = [];
  censoring(missing) = [];
  frequency(missing) = [];
  if isempty(left)
    error('Nelson:statistics:yOnlyMissing', 'Y must contain at least one value that is not NaN.');
  end
  if data.isInterval
    if any(left > right) || any(isinf(left) & isinf(right))
      error('Nelson:statistics:invalidIntervals', ...
        'Each row of Y must satisfy Y(:,1) <= Y(:,2) and contain at most one infinite value.');
    end
  elseif any(censoring ~= -1 & censoring ~= 0 & censoring ~= 1)
    error('Nelson:statistics:censoringValues101', 'Censoring values must be -1, 0, or 1.');
  end
  observed = frequency > 0;
  data.left = left(observed);
  data.right = right(observed);
  data.censoring = censoring(observed);
  data.frequency = cast(frequency(observed), data.outputClass);
end
%=============================================================================
function [f, x, flo, fup] = vectorEcdfLocal(data, opts)
  t = data.left;
  c = data.censoring;
  w = data.frequency;
  z = cast(norminv(1 - opts.Alpha / 2, 0, 1), data.outputClass);
  if ~any(c == -1)
    [f, x, flo, fup] = rightCensoredLocal(t, c, w, z, opts.Function, data.outputClass);
    return
  end
  if ~any(c == 1)
    [cdf, x, variance] = leftCensoredLocal(t, c, w);
  else
    [cdf, x, variance] = mixedCensoredLocal(t, c, w, opts);
  end
  if isempty(cdf)
    f = cdf;
    flo = [];
    fup = [];
    return
  end
  [f, flo, fup] = transformLocal(cdf, z * sqrt(variance), opts.Function);
end
%=============================================================================
function [f, x, flo, fup] = rightCensoredLocal(t, c, w, z, functionName, outputClass)
  [times, atRisk, events] = eventTableLocal(t, c, w);
  if isempty(times)
    f = zeros(0, 1, outputClass);
    x = zeros(0, 1, outputClass);
    flo = [];
    fup = [];
    return
  end
  survivor = cumprod(1 - events ./ atRisk);
  cdf = 1 - survivor;
  % Greenwood variance, NaN once every subject at risk has failed
  variance = survivor .^ 2 .* cumsum(events ./ (atRisk .* (atRisk - events)));
  x = [min(t); times];
  if strcmp(functionName, 'cumhazard')
    f = cumsum(events ./ atRisk);
    half = z * sqrt(cumsum(events ./ atRisk .^ 2));
    flo = f - half;
    flo(flo < 0) = 0;
    fup = f + half;
  else
    if strcmp(functionName, 'survivor')
      f = survivor;
    else
      f = cdf;
    end
    half = z * sqrt(variance);
    flo = clampLocal(f - half);
    fup = clampLocal(f + half);
  end
  first = zeros(1, 1, outputClass);
  if strcmp(functionName, 'survivor')
    first(1) = 1;
  end
  f = [first; f];
  flo = [NaN; flo];
  fup = [NaN; fup];
end
%=============================================================================
function [cdf, x, variance] = leftCensoredLocal(t, c, w)
  % Kaplan-Meier estimate on reversed time, left censoring becoming right censoring
  [times, atRisk, events] = eventTableLocal(-t, double(c == -1), w);
  if isempty(times)
    cdf = zeros(0, 1, class(t));
    x = zeros(0, 1, class(t));
    variance = zeros(0, 1, class(t));
    return
  end
  survivor = cumprod(1 - events ./ atRisk);
  variance = survivor .^ 2 .* cumsum(events ./ (atRisk .* (atRisk - events)));
  x = -flipud(times);
  cdf = flipud(survivor);
  variance = flipud(variance);
end
%=============================================================================
function [cdf, x, variance] = mixedCensoredLocal(t, c, w, opts)
  % cells end at the uncensored and left-censored values, the last one is unbounded
  grid = unique(t(c ~= 1));
  last = numel(grid);
  below = countBelowLocal(grid, t, true);
  first = below;
  stop = below;
  first(c == -1) = 1;
  first(c == 1) = below(c == 1) + 1;
  stop(c == 1) = last + 1;
  masses = turnbullLocal(first, stop, double(w), last + 1, opts);
  cumulative = cumsum(masses);
  variance = informationVarianceLocal(first, stop, double(w), masses);
  x = [min(t); grid];
  cdf = cast([0; cumulative(1:last)], class(t));
  variance = cast([NaN; variance(1:last)], class(t));
end
%=============================================================================
function variance = informationVarianceLocal(first, stop, w, masses)
  % variance of the cumulative masses from the observed information, the last mass being dependent
  m = numel(masses);
  n = numel(w);
  cumulative = [0; cumsum(masses)];
  mass = cumulative(stop + 1) - cumulative(first);
  marks = zeros(n, m + 1);
  marks(sub2ind([n, m + 1], (1:n)', first)) = 1;
  marks(sub2ind([n, m + 1], (1:n)', stop + 1)) = -1;
  cover = cumsum(marks, 2);
  cover = cover(:, 1:m);
  information = cover' * (cover .* (w ./ mass .^ 2));
  reduce = [eye(m - 1); -ones(1, m - 1)];
  covariance = pinv(reduce' * information * reduce);
  variance = diag(cumsum(cumsum(covariance, 1), 2));
  variance = [variance; 0];
end
%=============================================================================
function [f, x] = intervalEcdfLocal(data, opts)
  left = data.left;
  right = data.right;
  % an exact observation x becomes the interval (x - eps(x), x]
  exact = left == right;
  left(exact) = left(exact) - eps(left(exact));
  [lower, upper, first, stop] = innermostLocal(left, right);
  masses = turnbullLocal(first, stop, double(data.frequency), numel(lower), opts);
  cumulative = cumsum(masses);
  support = masses > 0;
  lower = lower(support);
  upper = upper(support);
  x = [min(left), lower(1); lower, upper];
  cdf = cast([0; cumulative(support)], data.outputClass);
  % the masses add up to one, so the last value is exactly one
  cdf(end) = 1;
  switch opts.Function
    case 'survivor'
      f = 1 - cdf;
    case 'cumhazard'
      f = -log(1 - cdf);
    otherwise
      f = cdf;
  end
end
%=============================================================================
function [lower, upper, first, stop] = innermostLocal(left, right)
  % innermost intervals: a left end directly followed by a right end, right ends sorting first on ties
  n = numel(left);
  ends = [right; left];
  kind = [zeros(n, 1); ones(n, 1)];
  [~, order] = sortrows([double(ends), kind]);
  ends = ends(order);
  kind = kind(order);
  start = find(kind(1:end - 1) == 1 & kind(2:end) == 0);
  lower = ends(start);
  upper = ends(start + 1);
  % each observation covers the innermost intervals first to stop
  first = countBelowLocal(lower, left, false) + 1;
  stop = countBelowLocal(upper, right, true);
end
%=============================================================================
function count = countBelowLocal(sortedValues, queries, inclusive)
  % number of sorted values below each query, or at it when inclusive
  m = numel(sortedValues);
  values = double([sortedValues(:); queries(:)]);
  if inclusive
    tags = [zeros(m, 1); ones(numel(queries), 1)];
  else
    tags = [ones(m, 1); zeros(numel(queries), 1)];
  end
  [~, order] = sortrows([values, tags]);
  isValue = order <= m;
  running = cumsum(isValue);
  count = zeros(numel(queries), 1);
  count(order(~isValue) - m) = running(~isValue);
end
%=============================================================================
function p = turnbullLocal(first, stop, w, m, opts)
  % maximum likelihood masses: EM steps, with an ICM step every ICMFrequency iterations
  total = sum(w);
  p = ones(m, 1) / m;
  F = cumsum(p);
  converged = false;
  for iteration = 1:opts.IterationLimit
    if opts.ICMFrequency > 0 && mod(iteration, opts.ICMFrequency) == 0
      next = icmStepLocal(F, first, stop, w);
      p = diff([0; next]);
    else
      cumulative = [0; F];
      ratio = w ./ (cumulative(stop + 1) - cumulative(first));
      share = cumsum(accumarray([first; stop + 1], [ratio; -ratio], [m + 1, 1]));
      p = p .* share(1:m) / total;
      next = cumsum(p);
    end
    change = norm(next - F);
    F = next;
    if change < opts.Tolerance
      converged = true;
      break
    end
  end
  if ~converged
    warning('Nelson:statistics:iterationLimitReached', 'Iteration limit reached before convergence.');
  end
end
%=============================================================================
function F = icmStepLocal(F, first, stop, w)
  % iterative convex minorant step on the cumulative masses, halved until the likelihood increases
  m = numel(F);
  cumulative = [0; F];
  mass = cumulative(stop + 1) - cumulative(first);
  ratio = w ./ mass;
  curvature = w ./ mass .^ 2;
  gradient = accumarray(stop + 1, ratio, [m + 1, 1]) - accumarray(first, ratio, [m + 1, 1]);
  weight = accumarray(stop + 1, curvature, [m + 1, 1]) + accumarray(first, curvature, [m + 1, 1]);
  gradient = gradient(2:m);
  weight = weight(2:m);
  weight(weight == 0) = 1;
  target = pavaLocal(F(1:m - 1) + gradient ./ weight, weight);
  proposal = [min(max(target, 0), 1); F(m)];
  base = sum(w .* log(mass));
  lambda = 1;
  for k = 1:30
    trial = F + lambda * (proposal - F);
    cumulative = [0; trial];
    mass = cumulative(stop + 1) - cumulative(first);
    if all(mass > 0) && sum(w .* log(mass)) > base
      F = trial;
      return
    end
    lambda = lambda / 2;
  end
end
%=============================================================================
function y = pavaLocal(y, weight)
  % weighted nondecreasing least squares fit by pooling adjacent violators
  n = numel(y);
  value = zeros(n, 1);
  total = zeros(n, 1);
  count = zeros(n, 1);
  top = 0;
  for k = 1:n
    top = top + 1;
    value(top) = y(k);
    total(top) = weight(k);
    count(top) = 1;
    while top > 1 && value(top - 1) > value(top)
      merged = total(top - 1) + total(top);
      value(top - 1) = (total(top - 1) * value(top - 1) + total(top) * value(top)) / merged;
      total(top - 1) = merged;
      count(top - 1) = count(top - 1) + count(top);
      top = top - 1;
    end
  end
  y = reshape(repelem(value(1:top), count(1:top)), [], 1);
end
%=============================================================================
function [times, atRisk, events] = eventTableLocal(t, c, w)
  % distinct uncensored times with the weight at risk and the weight failing at each
  [t, order] = sort(t);
  c = c(order);
  w = w(order);
  firstOfGroup = [true; t(2:end) ~= t(1:end - 1)];
  risk = flipud(cumsum(flipud(double(w))));
  events = accumarray(cumsum(firstOfGroup), double(w) .* (c == 0));
  times = t(firstOfGroup);
  atRisk = risk(firstOfGroup);
  hasEvent = events > 0;
  times = times(hasEvent);
  atRisk = cast(atRisk(hasEvent), class(t));
  events = cast(events(hasEvent), class(t));
end
%=============================================================================
function [f, flo, fup] = transformLocal(cdf, half, functionName)
  low = clampLocal(cdf - half);
  up = clampLocal(cdf + half);
  switch functionName
    case 'survivor'
      f = 1 - cdf;
      flo = 1 - up;
      fup = 1 - low;
    case 'cumhazard'
      % the half width of the cdf bounds is kept on the cumulative hazard
      f = -log(1 - cdf);
      flo = f - half;
      flo(flo < 0) = 0;
      fup = f + half;
    otherwise
      f = cdf;
      flo = low;
      fup = up;
  end
end
%=============================================================================
function v = clampLocal(v)
  v(v < 0) = 0;
  v(v > 1) = 1;
end
%=============================================================================
function plotEcdfLocal(parent, x, f, flo, fup, opts)
  if isempty(parent)
    target = {};
  else
    target = {parent};
  end
  if size(x, 2) == 2
    % each support interval joins the estimate before it to the estimate after it
    xs = reshape(x.', [], 1);
    ys = reshape([[f(1); f(1:end - 1)], f].', [], 1);
    plot(target{:}, xs, ys);
  elseif strcmp(opts.Bounds, 'on')
    stairs(target{:}, x, [flo f fup]);
  else
    stairs(target{:}, x, f);
  end
end
%=============================================================================
