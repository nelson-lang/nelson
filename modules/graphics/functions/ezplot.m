%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = ezplot(varargin)
  % ezplot(f), ezplot(f, [xmin xmax]), ezplot(f2, [xmin xmax ymin ymax]),
  % ezplot(x, y), ezplot(x, y, [tmin tmax]), ezplot(ax, ...), h = ezplot(...)
  nargoutchk(0, 1);
  [parent, args] = graphicsParseParent(varargin);
  if isempty(args)
    error('Nelson:ezplot:notEnoughInputs', 'Not enough input arguments.');
  end
  [first, firstVars, firstLabel] = ezFunction(args{1});
  parametric = numel(args) >= 2 && isFunctionInput(args{2});
  if isempty(parent)
    ax = newplot();
  else
    ax = newplot(parent);
  end
  if parametric
    [second, ~, secondLabel] = ezFunction(args{2});
    domain = ezDomain(args(3:end), [0, 2 * pi], 2);
    h = parametricCurve(ax, first, second, domain);
    titleText = ['x = ', firstLabel, ', y = ', secondLabel];
    xText = 'x';
    yText = 'y';
  elseif numel(firstVars) >= 2
    domain = ezDomain(args(2:end), [-2 * pi, 2 * pi, -2 * pi, 2 * pi], 4);
    h = implicitCurve(ax, first, domain);
    titleText = [firstLabel, ' = {0}'];
    xText = texlabel(firstVars{1});
    yText = texlabel(firstVars{2});
  else
    domain = ezDomain(args(2:end), [-2 * pi, 2 * pi], 2);
    h = explicitCurve(ax, first, domain);
    titleText = firstLabel;
    xText = texlabel(firstVars{1});
    yText = '';
  end
  title(ax, titleText);
  xlabel(ax, xText);
  ylabel(ax, yText);
  if ~ishold(ax)
    box(ax, 'on');
  end
  if nargout > 0
    varargout{1} = h;
  end
end
%=============================================================================
function tf = isFunctionInput(value)
  tf = ischar(value) || (isstring(value) && isscalar(value)) || isa(value, 'function_handle');
end
%=============================================================================
function [fun, vars, label] = ezFunction(value)
  % the function, its variable names and the TeX text of its expression
  if isa(value, 'function_handle')
    text = func2str(value);
    if startsWith(text, '@(')
      closing = find(text == ')', 1);
      vars = strtrim(strsplit(text(3:closing - 1), ','));
      body = text(closing + 1:end);
    else
      vars = {'x'};
      body = text;
    end
    if isempty(vars) || isempty(vars{1})
      vars = {'x'};
    end
    fun = value;
    label = texlabel(body);
    return
  end
  if ~isFunctionInput(value)
    error('Nelson:ezplot:invalidExpression', 'The function must be a text expression or a function handle.');
  end
  body = char(value);
  vars = symvar(body);
  if isempty(vars)
    vars = {'x'};
  end
  vars = vars(:)';
  fun = str2func(['@(', strjoin(vars, ','), ') ', vectorize(body)]);
  label = texlabel(body);
end
%=============================================================================
function domain = ezDomain(args, default, count)
  domain = default;
  if isempty(args)
    return
  end
  value = args{1};
  if ~(isnumeric(value) && isreal(value) && any(numel(value) == [2, count]) && all(isfinite(value)))
    error('Nelson:ezplot:invalidDomain', 'The domain must be a vector of %d finite values.', count);
  end
  domain = double(value(:)');
  if count == 4 && numel(domain) == 2
    domain = [domain, domain];
  end
end
%=============================================================================
function h = explicitCurve(ax, fun, domain)
  % 434 points over the part of the domain where the function is real
  domain = realDomain(fun, domain);
  x = linspace(domain(1), domain(2), 434);
  y = evaluateOn(fun, x);
  limits = explicitYLimits(y);
  y = breakAtPoles(y, limits);
  h = plot(ax, x, y);
  xlim(ax, domain);
  ylim(ax, limits);
end
%=============================================================================
function y = breakAtPoles(y, limits)
  % two neighbours on opposite sides out of the limits: the farther one is dropped
  above = real(y) > limits(2);
  below = real(y) < limits(1);
  jumps = find((above(1:end - 1) & below(2:end)) | (below(1:end - 1) & above(2:end)));
  for k = jumps
    if abs(y(k)) > abs(y(k + 1))
      y(k) = NaN;
    else
      y(k + 1) = NaN;
    end
  end
end
%=============================================================================
function domain = realDomain(fun, domain)
  x = linspace(domain(1), domain(2), 434);
  y = evaluateOn(fun, x);
  isReal = imag(y) == 0;
  if all(isReal) || ~any(isReal)
    return
  end
  first = find(isReal, 1);
  last = find(isReal, 1, 'last');
  if first > 1
    domain(1) = realEdge(fun, x(first - 1), x(first));
  end
  if last < numel(x)
    domain(2) = realEdge(fun, x(last + 1), x(last));
  end
end
%=============================================================================
function edge = realEdge(fun, outside, inside)
  % the boundary of the real part, by bisection
  for k = 1:60
    middle = (outside + inside) / 2;
    if imag(evaluateOn(fun, middle)) == 0
      inside = middle;
    else
      outside = middle;
    end
  end
  edge = inside;
  if abs(edge) < 1e-9
    edge = 0;
  end
end
%=============================================================================
function y = evaluateOn(fun, x)
  % a function that does not work element by element is called point by point
  try
    y = fun(x);
  catch
    y = [];
  end
  if ~isequal(size(y), size(x))
    if isscalar(y)
      y = repmat(y, size(x));
    else
      y = arrayfun(@(v) double(fun(v)), x);
    end
  end
  y = double(y);
end
%=============================================================================
function limits = explicitYLimits(y)
  % the range of the values, without the tails that run away (near a pole), plus a margin
  y = real(y(imag(y) == 0));
  values = sort(y(isfinite(y)));
  n = numel(values);
  if n == 0
    limits = [-1, 1];
    return
  end
  if values(end) == values(1)
    limits = values(1) + [-1, 1];
    return
  end
  k = round(0.04 * n);
  low = values(1);
  high = values(end);
  coreLow = values(k + 1);
  coreHigh = values(n - k);
  core = coreHigh - coreLow;
  lowClipped = low < coreLow - 0.3 * core;
  highClipped = high > coreHigh + 0.3 * core;
  if lowClipped
    low = coreLow;
  end
  if highClipped
    high = coreHigh;
  end
  margin = 0.32 * std(values(values >= low & values <= high));
  limits = [low - margin * ~lowClipped, high + margin * ~highClipped];
  if ~(limits(2) > limits(1))
    limits = mean(limits) + [-1, 1];
  end
end
%=============================================================================
function h = implicitCurve(ax, fun, domain)
  % the zero level of f(x, y) on a 251-by-251 grid
  x = linspace(domain(1), domain(2), 251);
  y = linspace(domain(3), domain(4), 251);
  [X, Y] = meshgrid(x, y);
  try
    Z = fun(X, Y);
  catch
    Z = [];
  end
  if ~isequal(size(Z), size(X))
    Z = arrayfun(@(a, b) double(fun(a, b)), X, Y);
  end
  Z = double(Z);
  Z(imag(Z) ~= 0) = NaN;
  [~, h] = contour(ax, x, y, real(Z), [0, 0]);
  xlim(ax, domain(1:2));
  ylim(ax, domain(3:4));
end
%=============================================================================
function h = parametricCurve(ax, funX, funY, domain)
  % 300 values of t, axes of equal units
  t = linspace(domain(1), domain(2), 300);
  x = evaluateOn(funX, t);
  y = evaluateOn(funY, t);
  h = plot(ax, x, y);
  equalUnitLimits(ax, x, y);
end
%=============================================================================
function equalUnitLimits(ax, x, y)
  % equal units: the tight range of one direction, the other widened to fill the plot box
  finite = isfinite(x) & isfinite(y);
  if ~any(finite)
    return
  end
  xRange = [min(x(finite)), max(x(finite))];
  yRange = [min(y(finite)), max(y(finite))];
  units = ax.Units;
  ax.Units = 'pixels';
  box = ax.Position;
  ax.Units = units;
  ratio = box(3) / box(4);
  xSpan = max(diff(xRange), diff(yRange) * ratio);
  ySpan = xSpan / ratio;
  if xSpan > 0 && ySpan > 0
    xlim(ax, mean(xRange) + xSpan / 2 * [-1, 1]);
    ylim(ax, mean(yRange) + ySpan / 2 * [-1, 1]);
  end
  ax.DataAspectRatio = [1, 1, 1];
end
%=============================================================================
