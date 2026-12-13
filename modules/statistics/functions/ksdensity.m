%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [f, xi, bw] = ksdensity(x, pts, varargin)
  narginchk(1, Inf);
  nargoutchk(0, 3);
  args = varargin;
  if nargin >= 2
    args = [{pts}, args];
  end
  parent = [];
  if isAxesHandleLocal(x) && ~isempty(args) && isnumeric(args{1})
    parent = x;
    x = args{1};
    args = args(2:end);
  end
  pts = [];
  if ~isempty(args) && ~isTextLocal(args{1})
    pts = args{1};
    args = args(2:end);
  end
  opts = parseOptionsLocal(args);
  plotFcn = '';
  if isBivariateLocal(x)
    [density, points, bandwidth] = bivariateLocal(x, pts, opts);
    plotFcn = opts.PlotFcn;
  else
    [density, points, bandwidth] = univariateLocal(x, pts, opts);
  end
  if nargout == 0
    % a call without outputs only plots: the outputs stay unset, so no ans is displayed
    ksdensityPlot(parent, points, density, plotFcn);
    return;
  end
  f = density;
  xi = points;
  bw = bandwidth;
end
%=============================================================================
function [density, points, bandwidth] = univariateLocal(x, pts, opts)
  if isfield(opts.given, 'PlotFcn')
    error('Nelson:statistics:unknownOption', 'Unknown option.');
  end
  data = prepareDataLocal(x, opts);
  kernel = kernelLocal(opts.Kernel, opts.Function);
  [bandwidth, data] = bandwidthLocal(data, opts.Bandwidth);
  [points, evalPoints, appendZero] = pointsLocal(data, kernel, bandwidth, pts, ~isempty(pts), opts);
  if strcmp(opts.Function, 'icdf')
    density = inverseCdfLocal(data, kernel, bandwidth, evalPoints);
  else
    density = estimateLocal(data, kernel, bandwidth, evalPoints, opts.Function);
  end
  if appendZero
    % the estimate drops to zero after the last uncensored observation
    points = [points, points(end)];
    density = [density, 0];
  end
  density = cast(reshape(density, size(points)), class(points));
  bandwidth = cast(bandwidth, data.bandwidthClass);
end
%=============================================================================
function [density, points, bandwidth] = bivariateLocal(x, pts, opts)
  % two-column data: product kernel estimate of the joint pdf, cdf or survivor function
  if isfield(opts.given, 'NumPoints') || isfield(opts.given, 'Censoring')
    error('Nelson:statistics:unknownOption', 'Unknown option.');
  end
  if ~any(strcmp(opts.Function, {'pdf', 'cdf', 'survivor'}))
    error('Nelson:statistics:bivariateFunctionType', ...
      'Function must be ''pdf'', ''cdf'' or ''survivor'' for two-column data.');
  end
  data = prepareDataLocal(x, opts);
  kernel = kernelLocal(opts.Kernel, opts.Function);
  [bandwidth, data] = bandwidthLocal(data, opts.Bandwidth);
  if isempty(pts)
    points = bivariateGridLocal(data, kernel, bandwidth);
  elseif (isnumeric(pts) || islogical(pts)) && isreal(pts) && ismatrix(pts) && size(pts, 2) == 2
    points = pts;
    if ~isa(points, 'single')
      points = double(points);
    end
  else
    error('Nelson:statistics:pointsTwoColumnMatrix', 'Points must be a nonempty real two-column matrix.');
  end
  density = bivariateEstimateLocal(data, kernel, bandwidth, double(points), opts.Function);
  density = cast(density, class(points));
  bandwidth = cast(reshape(bandwidth, data.bandwidthSize), data.bandwidthClass);
end
%=============================================================================
function tf = isBivariateLocal(x)
  tf = ismatrix(x) && size(x, 1) > 1 && size(x, 2) == 2;
end
%=============================================================================
function tf = isAxesHandleLocal(value)
  tf = false;
  if ~(isscalar(value) && ~isnumeric(value) && exist('isgraphics') ~= 0)
    return
  end
  tf = isgraphics(value, 'axes');
end
%=============================================================================
function tf = isTextLocal(value)
  tf = ischar(value) || (isstring(value) && isscalar(value));
end
%=============================================================================
function opts = parseOptionsLocal(args)
  names = {'Bandwidth', 'Width', 'Function', 'NumPoints', 'Support', 'Weights', 'Censoring', 'Kernel', ...
    'BoundaryCorrection', 'PlotFcn'};
  opts = struct('Bandwidth', [], 'Function', 'pdf', 'NumPoints', 100, 'Support', 'unbounded', ...
    'Weights', [], 'Censoring', [], 'Kernel', 'normal', 'BoundaryCorrection', 'log', 'PlotFcn', 'surf', ...
    'given', struct());
  k = 1;
  while k <= length(args)
    if ~isTextLocal(args{k})
      error('Nelson:statistics:unknownOption', 'Unknown option.');
    end
    name = matchNameLocal(char(args{k}), names);
    if isempty(name)
      error('Nelson:statistics:unknownOption', 'Unknown option.');
    end
    if k == length(args)
      error('Nelson:statistics:nameValueArgumentFollowedValue', 'Name-value argument must be followed by a value.');
    end
    value = args{k + 1};
    opts.given.(name) = true;
    switch name
      case {'Bandwidth', 'Width'}
        opts.Bandwidth = value;
      case 'Function'
        opts.Function = matchChoiceLocal(value, {'pdf', 'cdf', 'survivor', 'cumhazard', 'icdf'});
        if isempty(opts.Function)
          error('Nelson:statistics:unsupportedFunctionType', 'Unsupported %s.', 'function type');
        end
      case 'NumPoints'
        if ~(isnumeric(value) && isscalar(value) && isreal(value) && ~isnan(value))
          error('Nelson:statistics:numPointsScalar', 'NumPoints must be a numeric scalar.');
        end
        opts.NumPoints = max(floor(double(value)), 0);
      case 'BoundaryCorrection'
        opts.BoundaryCorrection = matchChoiceLocal(value, {'log', 'reflection'});
        if isempty(opts.BoundaryCorrection)
          error('Nelson:statistics:unsupportedBoundaryCorrection', 'Unsupported %s.', 'boundary correction');
        end
      case 'PlotFcn'
        opts.PlotFcn = matchChoiceLocal(value, {'contour', 'plot3', 'surf', 'surfc'});
        if isempty(opts.PlotFcn)
          error('Nelson:statistics:unsupportedPlotFunction', 'Unsupported %s.', 'plot function');
        end
      otherwise
        opts.(name) = value;
    end
    k = k + 2;
  end
end
%=============================================================================
function name = matchNameLocal(value, names)
  % exact names first, then a unique case-insensitive prefix
  name = '';
  exact = strcmpi(value, names);
  if any(exact)
    name = names{find(exact, 1)};
    return
  end
  if isempty(value)
    return
  end
  hits = find(strncmpi(value, names, length(value)));
  if isscalar(hits)
    name = names{hits};
  end
end
%=============================================================================
function choice = matchChoiceLocal(value, choices)
  choice = '';
  if isTextLocal(value)
    choice = matchNameLocal(strtrim(char(value)), choices);
  end
end
%=============================================================================
function data = prepareDataLocal(x, opts)
  bivariate = isBivariateLocal(x);
  if ~((isa(x, 'double') || isa(x, 'single')) && isreal(x) && ~issparse(x) && ~isempty(x) && ...
      (isvector(x) || bivariate))
    error('Nelson:statistics:xFloatVector', ...
      'X must be a nonempty real vector or two-column matrix of class double or single.');
  end
  data.bandwidthClass = class(x);
  if bivariate
    x = double(x);
  else
    x = double(x(:));
  end
  n = size(x, 1);
  weights = ones(n, 1);
  if ~isempty(opts.Weights)
    if ~(isnumeric(opts.Weights) || islogical(opts.Weights)) || numel(opts.Weights) ~= n
      error('Nelson:statistics:weightsMatchX', '%s must match X.', 'Weights');
    end
    weights = double(opts.Weights(:));
  end
  censoring = zeros(n, 1);
  if ~isempty(opts.Censoring)
    if ~(isnumeric(opts.Censoring) || islogical(opts.Censoring)) || numel(opts.Censoring) ~= n
      error('Nelson:statistics:censoringMatchX', '%s must match X.', 'Censoring');
    end
    censoring = double(opts.Censoring(:));
    if any(censoring ~= 0 & censoring ~= 1 & ~isnan(censoring))
      error('Nelson:statistics:censoringLogical', 'Censoring must contain only 0 and 1 values.');
    end
  end
  keep = ~(any(isnan(x), 2) | isnan(weights) | isnan(censoring));
  x = x(keep, :);
  weights = weights(keep);
  censored = censoring(keep) == 1;
  if isempty(x)
    error('Nelson:statistics:xContainLeastOneValid', 'X must contain at least one valid observation.');
  end
  data.support = supportLocal(opts.Support, opts.BoundaryCorrection, x);
  if all(censored)
    error('Nelson:statistics:allCensored', 'Cannot estimate the density when all observations are censored.');
  end
  data.x = x;
  data.t = x;
  for j = 1:size(x, 2)
    data.t(:, j) = forwardLocal(x(:, j), data.support(j));
  end
  data.tAll = data.t;
  data.censored = censored;
  data.rawWeights = weights;
end
%=============================================================================
function s = supportLocal(support, correction, x)
  needsReflection = false;
  if isTextLocal(support)
    name = matchChoiceLocal(support, {'unbounded', 'positive', 'nonnegative', 'negative'});
    switch name
      case 'unbounded'
        bounds = [-Inf, Inf];
      case 'positive'
        bounds = [0, Inf];
      case 'nonnegative'
        % a lower bound just below zero keeps zero inside the open support
        bounds = [-eps(0), Inf];
        needsReflection = true;
      case 'negative'
        bounds = [-Inf, 0];
        needsReflection = true;
      otherwise
        error('Nelson:statistics:unsupportedSupport', 'Unsupported %s.', 'support');
    end
    bounds = repmat(bounds(:), 1, size(x, 2));
  elseif size(x, 2) == 1
    if ~(isnumeric(support) && isreal(support) && numel(support) == 2 && support(1) < support(2))
      error('Nelson:statistics:supportTwoElementIncreasingVector', 'Support must be a two-element increasing vector.');
    end
    bounds = double(support(:));
  else
    % two-column data: the first row holds the lower bounds, the second the upper bounds
    if ~(isnumeric(support) && isreal(support) && isequal(size(support), [2, 2]))
      error('Nelson:statistics:supportTwoByTwoMatrix', 'Support must be a 2-by-2 matrix of lower and upper bounds.');
    end
    bounds = double(support);
    if any(bounds(1, :) >= bounds(2, :))
      error('Nelson:statistics:supportBoundsOrder', ...
        'Each lower bound of the support must be less than its upper bound.');
    end
  end
  for j = size(x, 2):-1:1
    s(j) = boundsLocal(bounds(1, j), bounds(2, j), correction, needsReflection, x(:, j));
  end
end
%=============================================================================
function s = boundsLocal(L, U, correction, needsReflection, x)
  % bounds of one column and the way they are handled: none, log, logit or reflection
  s.L = L;
  s.U = U;
  if (isfinite(s.L) && any(x <= s.L)) || (isfinite(s.U) && any(x >= s.U))
    error('Nelson:statistics:dataOutsideSupport', 'X values must be strictly inside the support.');
  end
  if isinf(s.L) && isinf(s.U)
    s.kind = 'unbounded';
  elseif strcmp(correction, 'reflection')
    s.kind = 'reflection';
  elseif needsReflection
    error('Nelson:statistics:reflectionRequired', ...
      'BoundaryCorrection must be ''reflection'' when Support is ''nonnegative'' or ''negative''.');
  elseif isinf(s.U)
    s.kind = 'log';
  else
    s.kind = 'logit';
  end
end
%=============================================================================
function t = forwardLocal(x, s)
  switch s.kind
    case 'log'
      t = log(x - s.L);
    case 'logit'
      t = log(x - s.L) - log(s.U - x);
    otherwise
      t = x;
  end
end
%=============================================================================
function x = inverseLocal(t, s)
  switch s.kind
    case 'log'
      x = s.L + exp(t);
    case 'logit'
      e = exp(t);
      x = (s.U * e + s.L) ./ (1 + e);
    otherwise
      x = t;
  end
end
%=============================================================================
function kernel = kernelLocal(value, functionName)
  kernel.fun = [];
  kernel.name = '';
  if isTextLocal(value)
    kernel.name = matchNameLocal(char(value), {'normal', 'box', 'triangle', 'epanechnikov'});
    if isempty(kernel.name)
      kernel.fun = str2func(char(value));
    end
  elseif isa(value, 'function_handle')
    kernel.fun = value;
  else
    error('Nelson:statistics:kernelNameOrHandle', 'Kernel must be a kernel name or a function handle.');
  end
  switch kernel.name
    case 'box'
      kernel.cutoff = sqrt(3);
    case 'triangle'
      kernel.cutoff = sqrt(6);
    case 'epanechnikov'
      kernel.cutoff = sqrt(5);
    otherwise
      kernel.cutoff = 3;
  end
  if isempty(kernel.name)
    kernel.name = 'custom';
    if strcmp(functionName, 'icdf')
      error('Nelson:statistics:icdfCustomKernel', 'Inverse cdf is not available for a custom kernel.');
    end
  end
end
%=============================================================================
function [bw, data] = bandwidthLocal(data, value)
  t = data.t;
  censored = data.censored;
  if any(censored)
    [data.t, data.w, mass] = kaplanMeierLocal(t, censored, data.rawWeights);
    data.mass = mass;
  else
    total = sum(data.rawWeights);
    data.w = data.rawWeights;
    if total ~= 0
      data.w = data.rawWeights / total;
    end
    data.mass = 1;
  end
  data = centersLocal(data, t, censored);
  method = '';
  if isempty(value)
    method = 'normal-approx';
  elseif isTextLocal(value)
    method = matchChoiceLocal(value, {'normal-approx', 'plug-in'});
    if isempty(method)
      error('Nelson:statistics:unsupportedBandwidthMethod', 'Unsupported %s.', 'bandwidth method');
    end
  end
  d = size(t, 2);
  data.bandwidthSize = [1, d];
  if strcmp(method, 'normal-approx')
    bw = defaultBandwidthLocal(t, censored, data);
  elseif strcmp(method, 'plug-in')
    if d > 1
      error('Nelson:statistics:plugInBivariate', 'The plug-in bandwidth is not supported for two-column data.');
    end
    bw = plugInBandwidthLocal(t, censored, data);
  else
    if ~(isnumeric(value) && isreal(value) && isvector(value) && any(numel(value) == [1, d]) && all(value > 0))
      if d == 1
        error('Nelson:statistics:bandwidthPositiveScalar', '%s must be a positive scalar.', 'Bandwidth');
      end
      error('Nelson:statistics:bandwidthScalarOrPair', 'Bandwidth must be a positive scalar or a two-element vector.');
    end
    if isa(value, 'single')
      data.bandwidthClass = 'single';
    end
    if numel(value) == d
      data.bandwidthSize = size(value);
    end
    bw = double(value(:)') .* ones(1, d);
  end
end
%=============================================================================
function data = centersLocal(data, t, censored)
  % kernel centers of vector data: the data, their mirror images with reflection, the folding edge
  data.centers = data.t;
  data.centerWeights = data.w;
  data.edge = [];
  data.lastObserved = [];
  if size(t, 2) > 1
    return
  end
  s = data.support;
  if strcmp(s.kind, 'reflection')
    if isfinite(s.L)
      data.centers = [data.centers; 2 * s.L - data.t];
      data.centerWeights = [data.centerWeights; data.w];
    end
    if isfinite(s.U)
      data.centers = [data.centers; 2 * s.U - data.t];
      data.centerWeights = [data.centerWeights; data.w];
    end
  end
  if data.mass < 1
    % beyond the last uncensored value the estimate is folded at the next observation
    lastObserved = max(t(~censored));
    later = t(t > lastObserved);
    if ~isempty(later)
      data.edge = min(later);
      data.lastObserved = max(data.x(~censored));
    end
  end
end
%=============================================================================
function bw = defaultBandwidthLocal(t, censored, data)
  if strcmp(data.bandwidthClass, 'single')
    t = single(t);
  end
  d = size(t, 2);
  sig = zeros(1, d, class(t));
  for j = 1:d
    [sig(j), n] = spreadLocal(t(:, j), censored, data);
  end
  if all(sig > 0)
    bw = double(sig * (4 / ((d + 2) * n)) ^ (1 / (d + 4)));
  else
    % a constant column gives unit bandwidths
    bw = ones(1, d);
  end
end
%=============================================================================
function [sig, n] = spreadLocal(t, censored, data)
  % robust scale of the data: MAD or Kaplan-Meier quartiles, the range when it is zero
  if any(censored)
    observed = t(~censored);
    n = numel(observed);
    [cdfValues, steps] = kaplanMeierStepsLocal(t, censored, data.rawWeights);
    [cdfValues, keep] = unique(cdfValues);
    q = interp1(cdfValues, steps(keep), [0.25, 0.5, 0.75]);
    % without an upper quartile the spread comes from the lower half of the estimate
    if isnan(q(3))
      sig = (q(2) - q(1)) / 0.6745;
    else
      sig = (q(3) - q(1)) / 2 / 0.6745;
    end
    spread = max(observed) - min(observed);
  else
    n = numel(t);
    sig = median(abs(t - median(t))) / 0.6745;
    spread = max(t) - min(t);
  end
  if ~(sig > 0)
    sig = spread;
  end
end
%=============================================================================
function bw = plugInBandwidthLocal(t, censored, data)
  % improved Sheather-Jones plug-in rule on a binned sample over the support or the padded data range
  sample = t;
  if any(censored)
    sample = data.t;
  end
  if strcmp(data.bandwidthClass, 'single')
    t = single(t);
    sample = single(sample);
  end
  sig = spreadLocal(t, censored, data);
  lo = cast(data.support.L, class(sample));
  hi = cast(data.support.U, class(sample));
  if ~isfinite(lo)
    lo = min(sample) - sig;
  end
  if ~isfinite(hi)
    hi = max(sample) + sig;
  end
  range = hi - lo;
  if ~(isfinite(range) && range >= 0)
    error('Nelson:statistics:plugInBinningRange', ...
      'The plug-in bandwidth requires a finite and increasing binning range.');
  end
  if range == 0
    bw = 0;
    return
  end
  tStar = isjTime(double(sample), double(lo), double(hi), numel(unique(sample)));
  bw = sqrt(tStar) * double(range);
end
%=============================================================================
function [cdfValues, steps] = kaplanMeierStepsLocal(t, censored, weights)
  [times, jumps] = kaplanMeierLocal(t, censored, weights);
  cdfValues = [0; cumsum(jumps)];
  steps = [min(t); times];
end
%=============================================================================
function [times, jumps, mass] = kaplanMeierLocal(t, censored, weights)
  [t, order] = sort(t);
  observed = ~censored(order);
  weights = weights(order);
  atRisk = flipud(cumsum(flipud(weights)));
  first = [true; diff(t) ~= 0];
  group = cumsum(first);
  events = accumarray(group, weights .* observed);
  hasEvent = accumarray(group, double(observed)) > 0;
  times = t(first);
  risk = atRisk(first);
  times = times(hasEvent);
  survivor = cumprod(1 - events(hasEvent) ./ risk(hasEvent));
  jumps = -diff([1; survivor]);
  mass = 1 - survivor(end);
end
%=============================================================================
function [xi, evalPoints, appendZero] = pointsLocal(data, kernel, bw, pts, hasPoints, opts)
  appendZero = false;
  if hasPoints
    if ~((isnumeric(pts) || islogical(pts)) && isreal(pts) && (isvector(pts) || isempty(pts)))
      error('Nelson:statistics:pointsRealNumericVector', '%s must be a real numeric vector.', 'Points');
    end
    xi = pts;
    if ~isa(xi, 'single')
      xi = double(xi);
    end
    evalPoints = double(xi(:)');
    return
  end
  m = opts.NumPoints;
  if strcmp(opts.Function, 'icdf')
    evalPoints = (1:m) / (m + 1);
  else
    s = data.support;
    t = data.tAll;
    x = data.x;
    if strcmp(data.bandwidthClass, 'single')
      t = single(t);
      x = single(x);
      bw = single(bw);
    end
    [lo, hi] = gridRangeLocal(s, t, x, kernel.cutoff, bw);
    if ~isempty(data.edge)
      hi = data.lastObserved;
      lastT = forwardLocal(hi, s);
      appendZero = strcmp(opts.Function, 'pdf') && lastT >= data.edge - kernel.cutoff * bw;
    end
    evalPoints = linspace(lo, hi, m);
  end
  xi = evalPoints;
  evalPoints = double(evalPoints);
  if strcmp(data.bandwidthClass, 'single')
    xi = single(xi);
  end
end
%=============================================================================
function [lo, hi] = gridRangeLocal(s, t, x, cutoff, bw)
  % data range widened by cutoff bandwidths, clipped to the support with reflection
  if strcmp(s.kind, 'reflection')
    lo = max(s.L, min(x) - cutoff * bw);
    hi = min(s.U, max(x) + cutoff * bw);
  else
    lo = inverseLocal(min(t) - cutoff * bw, s);
    hi = inverseLocal(max(t) + cutoff * bw, s);
  end
end
%=============================================================================
function points = bivariateGridLocal(data, kernel, bw)
  % 30-by-30 grid listed column by column, as from meshgrid
  t = data.t;
  x = data.x;
  if strcmp(data.bandwidthClass, 'single')
    t = single(t);
    x = single(x);
    bw = single(bw);
  end
  % with a column of bandwidths, the second grid spans the first column limits widened by the second bandwidth
  source = 2;
  if isequal(data.bandwidthSize, [2, 1])
    source = 1;
  end
  [lo1, hi1] = gridRangeLocal(data.support(1), t(:, 1), x(:, 1), kernel.cutoff, bw(1));
  [lo2, hi2] = gridRangeLocal(data.support(2), t(:, source), x(:, source), kernel.cutoff, bw(2));
  [g1, g2] = meshgrid(linspace(lo1, hi1, 30), linspace(lo2, hi2, 30));
  points = [g1(:), g2(:)];
end
%=============================================================================
function f = estimateLocal(data, kernel, bw, x, functionName)
  s = data.support;
  % the normal kernel skips far data: always for the cdf, for the pdf when there are many points
  windowed = strcmp(kernel.name, 'normal') && (~strcmp(functionName, 'pdf') || numel(data.t) * numel(x) > 30000);
  if strcmp(functionName, 'pdf')
    f = zeros(size(x));
    inside = x > s.L & x < s.U;
    t = forwardLocal(x(inside), s);
    f(inside) = jacobianLocal(sumKernelLocal(data, kernel, bw, t, true, windowed), x(inside), s);
    % negative weights can make the sum negative
    f(f < 0) = 0;
    return
  end
  F = cdfLocal(data, kernel, bw, x, windowed);
  switch functionName
    case 'cdf'
      f = F;
    case 'survivor'
      f = 1 - F;
    otherwise
      survivor = 1 - F;
      f = -log(survivor);
      f(survivor <= 0) = NaN;
  end
end
%=============================================================================
function f = bivariateEstimateLocal(data, kernel, bw, x, functionName)
  s = data.support;
  below = any(x <= [s.L], 2);
  above = any(x >= [s.U], 2);
  missing = any(isnan(x), 2);
  inside = ~(below | above | missing);
  t = x(inside, :);
  for j = 1:2
    t(:, j) = forwardLocal(t(:, j), s(j));
  end
  isCdf = ~strcmp(functionName, 'pdf');
  reflected = any(strcmp({s.kind}, 'reflection'));
  windowed = strcmp(kernel.name, 'normal') && ...
    ((isCdf && ~reflected) || (~isCdf && numel(data.w) * size(x, 1) > 30000));
  f = zeros(size(x, 1), 1);
  if sum(data.rawWeights) == 0
    % weights summing to zero give no density and a cdf of 1
    f(inside) = double(isCdf);
  else
    f(inside) = ksdensityProductSum(kernel, t, data.t, data.w, bw, isCdf, s, windowed);
  end
  if isCdf
    % below a lower bound the cdf is 0, above an upper bound or at a NaN point it is 1
    f(isnan(f)) = 0;
    f(below) = 0;
    f(above | missing) = 1;
    if strcmp(functionName, 'survivor')
      f = 1 - f;
    end
    return
  end
  for j = 1:2
    f(inside) = jacobianLocal(f(inside), x(inside, j), s(j));
  end
  % negative weights or undefined values give a zero density
  f(~(f > 0)) = 0;
end
%=============================================================================
function f = jacobianLocal(f, x, s)
  % density of x from the density of its transform
  switch s.kind
    case 'log'
      f = f ./ (x - s.L);
    case 'logit'
      f = f .* (s.U - s.L) ./ ((x - s.L) .* (s.U - x));
  end
end
%=============================================================================
function F = cdfLocal(data, kernel, bw, x, windowed)
  s = data.support;
  F = zeros(size(x));
  below = x <= s.L;
  above = x >= s.U;
  inside = ~(below | above);
  F(above) = data.mass;
  F(inside) = sumKernelLocal(data, kernel, bw, forwardLocal(x(inside), s), false, windowed);
end
%=============================================================================
function f = sumKernelLocal(data, kernel, bw, t, isDensity, windowed)
  % weighted kernel sum at transformed points t, reflected copies of the data included
  centers = data.centers;
  w = data.centerWeights;
  edge = data.edge;
  beyond = false(size(t));
  if ~isempty(edge)
    beyond = t > edge;
    t(beyond) = edge;
  end
  % the reflected copies of a data value are windowed with it
  groups = numel(centers) / numel(data.t);
  f = kernelSumLocal(kernel, centers, w, t, bw, isDensity, windowed, groups);
  if ~isDensity && strcmp(data.support.kind, 'reflection') && isfinite(data.support.L)
    f = f - kernelSumLocal(kernel, centers, w, data.support.L, bw, false, false, groups);
  end
  if ~isempty(edge)
    % past the last uncensored value, the mass beyond the next observation is folded back
    folded = t >= edge - kernel.cutoff * bw;
    mirrored = kernelSumLocal(kernel, centers, w, 2 * edge - t(folded), bw, isDensity, windowed, groups);
    if isDensity
      f(folded) = f(folded) + mirrored;
      f(beyond) = 0;
    else
      f(folded) = f(folded) + sum(w) - mirrored;
    end
  end
end
%=============================================================================
function f = kernelSumLocal(kernel, centers, w, t, bw, isDensity, windowed, groups)
  % sum of w(j) * K((t(i) - centers(j)) / bw) in blocks of points to bound memory;
  % centers holds the data then each of their copies, all with the same weights
  f = zeros(size(t));
  n = numel(centers) / groups;
  if isempty(t) || n == 0
    return
  end
  centers = reshape(centers, n, groups);
  w = reshape(w(1:n), 1, n);
  if windowed && bw > 0
    f(:) = ksdensityWindowedSum(kernel, centers, w(:), t(:), bw, isDensity);
    return
  end
  blockSize = max(1, floor(2 ^ 20 / n));
  for first = 1:blockSize:numel(t)
    index = first:min(first + blockSize - 1, numel(t));
    x = t(index(:)');
    if bw == 0
      % a zero bandwidth leaves point masses: no density and a step cdf
      if ~isDensity
        f(index) = w * reshape(sum(reshape(double(x >= centers(:)), n, groups, []), 2), n, []);
      end
      continue
    end
    k = 0;
    for g = 1:groups
      k = k + ksdensityKernel(kernel, (x - centers(:, g)) / bw, ~isDensity);
    end
    if isDensity
      f(index) = (w * k) / bw;
    else
      f(index) = w * k;
    end
  end
end
%=============================================================================
function q = inverseCdfLocal(data, kernel, bw, p)
  s = data.support;
  q = NaN(size(p));
  q(p == 0) = s.L;
  q(p == 1 & data.mass == 1) = s.U;
  solve = p > 0 & p < 1 & p <= data.mass;
  if ~any(solve)
    return
  end
  target = p(solve);
  if bw == 0
    q(solve) = inverseLocal(pointMassQuantileLocal(data, target), s);
    return
  end
  if strcmp(s.kind, 'reflection')
    lo = max(s.L, min(data.t) - kernel.cutoff * bw);
    hi = min(s.U, max(data.t) + kernel.cutoff * bw);
  else
    lo = min(data.t) - kernel.cutoff * bw;
    hi = max(data.t) + kernel.cutoff * bw;
    if strcmp(kernel.name, 'normal')
      % the normal kernel has unbounded tails: widen the bracket until it holds every target
      while cdfAtLocal(data, kernel, bw, lo) > min(target)
        lo = lo - kernel.cutoff * bw;
      end
      while cdfAtLocal(data, kernel, bw, hi) < max(target)
        hi = hi + kernel.cutoff * bw;
      end
    end
  end
  if ~isempty(data.edge)
    hi = min(hi, data.edge);
  end
  q(solve) = inverseLocal(solveCdfLocal(data, kernel, bw, target, lo, hi), s);
end
%=============================================================================
function t = pointMassQuantileLocal(data, target)
  % first data value where the cumulative weight reaches each target
  [values, ~, group] = unique(data.t);
  cumulative = cumsum(accumarray(group(:), data.w(:)));
  t = zeros(size(target));
  for k = 1:numel(target)
    index = find(cumulative >= target(k), 1);
    if isempty(index)
      index = numel(values);
    end
    t(k) = values(index);
  end
end
%=============================================================================
function F = cdfAtLocal(data, kernel, bw, t)
  if strcmp(data.support.kind, 'reflection')
    F = cdfLocal(data, kernel, bw, t, false);
  else
    F = sumKernelLocal(data, kernel, bw, t, false, false);
  end
end
%=============================================================================
function t = solveCdfLocal(data, kernel, bw, target, lo, hi)
  % safeguarded Newton iterations on F(t) = target, vectorized over the targets
  grid = linspace(lo, hi, 101);
  gridCdf = cdfAtLocal(data, kernel, bw, grid);
  a = repmat(lo, size(target));
  b = repmat(hi, size(target));
  for k = 1:numel(target)
    index = find(gridCdf >= target(k), 1);
    if ~isempty(index)
      b(k) = grid(index);
      a(k) = grid(max(index - 1, 1));
    end
  end
  t = (a + b) / 2;
  for iteration = 1:200
    F = cdfAtLocal(data, kernel, bw, t);
    lower = F < target;
    a(lower) = t(lower);
    b(~lower) = t(~lower);
    density = densityAtLocal(data, kernel, bw, t);
    next = t - (F - target) ./ density;
    bad = ~(next > a & next < b);
    next(bad) = (a(bad) + b(bad)) / 2;
    done = abs(next - t) <= 2 * eps(max(abs(t), 1)) | b - a <= 2 * eps(max(abs(t), 1));
    t = next;
    if all(done)
      break
    end
  end
end
%=============================================================================
function f = densityAtLocal(data, kernel, bw, t)
  f = sumKernelLocal(data, kernel, bw, t, true, false);
end
%=============================================================================
