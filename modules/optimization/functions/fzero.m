%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, fval, exitflag, output] = fzero(fun, x0, options, varargin)
  if nargin == 1 && isstruct(fun)
    problem = fun;
    fun = problem.objective;
    x0 = problem.x0;
    options = [];
    if isfield(problem, 'options')
      options = problem.options;
    end
  elseif nargin < 2
    error('Nelson:notEnoughInputs', 'Not enough input arguments.');
  elseif nargin < 3
    options = [];
  end
  checkStartLocal(x0);
  opts = optimMergeOptions('fzero', options);
  ctx = struct('fun', fun, 'check', strcmpi(opts.FunValCheck, 'on'), ...
    'level', optimDisplayLevel(opts.Display), 'tolX', opts.TolX);
  ctx.extra = varargin;
  ctx.outputFcn = opts.OutputFcn;
  output = struct('intervaliterations', 0, 'iterations', 0, 'funcCount', 0, ...
    'algorithm', 'bisection, interpolation', 'message', '');
  x = [];
  fval = [];
  if optimOutputStop(ctx.outputFcn, [], valuesLocal(output, [], '', [], [], [], []), 'init')
    [exitflag, output] = finishLocal(ctx, -1, output, _('Stopped by output function.'));
    return
  end
  if isscalar(x0)
    [bracket, x, fval, exitflag, output] = searchLocal(ctx, x0, output);
  else
    [bracket, x, fval, exitflag, output] = endpointsLocal(ctx, x0, output);
  end
  if ~isempty(bracket)
    [x, fval, exitflag, output] = brentLocal(ctx, bracket, output);
  end
end
%=============================================================================
function checkStartLocal(x0)
  if ~isa(x0, 'double')
    error('Nelson:fzero:startNotDouble', 'Start point must be of type double.');
  end
  if numel(x0) ~= 1 && numel(x0) ~= 2
    error('Nelson:fzero:startSize', 'Start point must be a scalar or a two-element vector.');
  end
  if ~all(isfinite(x0))
    error('Nelson:fzero:startNotFinite', 'Start point must be finite.');
  end
end
%=============================================================================
function [bracket, x, fval, exitflag, output] = searchLocal(ctx, x0, output)
  % sign change searched from x0 with steps growing by sqrt(2)
  bracket = [];
  exitflag = 1;
  if strcmp(ctx.level, 'iter')
    fprintf('\n%s\n', sprintf(_('Search for a sign change around %g:'), x0));
  end
  f0 = valueLocal(ctx, x0);
  output.funcCount = 1;
  if ~isreal(f0) || ~isfinite(f0)
    error('Nelson:fzero:startValueNotFinite', 'Function value at the start point must be finite and real.');
  end
  x = x0;
  fval = f0;
  if f0 == 0
    [exitflag, output] = finishLocal(ctx, 1, output, _('Zero found.'), x, ...
      valuesLocal(output, f0, '', [], [], [], []));
    return
  end
  searchRowLocal(ctx, output, x0, f0, x0, f0, 'initial interval');
  if optimOutputStop(ctx.outputFcn, x0, valuesLocal(output, f0, 'initial interval', x0, x0, f0, f0), 'iter')
    [exitflag, output] = finishLocal(ctx, -1, output, _('Stopped by output function.'));
    return
  end
  a = x0;
  fa = f0;
  b = x0;
  fb = f0;
  if x0 == 0
    dx = 1 / 50;
  else
    dx = x0 / 50;
  end
  while (fa > 0) == (fb > 0)
    output.intervaliterations = output.intervaliterations + 1;
    dx = sqrt(2) * dx;
    [a, fa, b, fb, flag, point, output] = searchTryLocal(ctx, x0, dx, b, fb, output);
    if flag ~= 0
      [x, fval, exitflag, output] = searchFailureLocal(ctx, flag, point, output);
      return
    end
    searchRowLocal(ctx, output, a, fa, b, fb, 'search');
    if optimOutputStop(ctx.outputFcn, x0, valuesLocal(output, f0, 'search', a, b, fa, fb), 'iter')
      [exitflag, output] = finishLocal(ctx, -1, output, _('Stopped by output function.'));
      return
    end
  end
  bracket = struct('a', a, 'b', b, 'fa', fa, 'fb', fb);
end
%=============================================================================
function [a, fa, b, fb, flag, point, output] = searchTryLocal(ctx, x0, dx, b, fb, output)
  % the left point is tried first, the right point only when the left one gives no sign change
  a = x0 - dx;
  fa = valueLocal(ctx, a);
  output.funcCount = output.funcCount + 1;
  [flag, point] = searchStatusLocal(a, fa, fb);
  if flag ~= 0 || (fa > 0) ~= (fb > 0)
    return
  end
  b = x0 + dx;
  fb = valueLocal(ctx, b);
  [flag, point] = searchStatusLocal(b, fb, fa);
  % a right point that ends the search is not counted
  if flag == 0
    output.funcCount = output.funcCount + 1;
  end
end
%=============================================================================
function [flag, point] = searchStatusLocal(point, value, other)
  % -4 for a complex value, -3 for NaN or Inf, -6 for an infinite point without sign change
  flag = 0;
  if ~isreal(value)
    flag = -4;
  elseif ~isfinite(value)
    flag = -3;
  elseif (value > 0) == (other > 0) && ~isfinite(point)
    flag = -6;
  end
end
%=============================================================================
function [x, fval, exitflag, output] = searchFailureLocal(ctx, flag, point, output)
  x = NaN;
  fval = NaN;
  if flag == -6
    message = _('No sign change found before the search reached infinity; the function may have no zero.');
  elseif flag == -4
    message = sprintf(_('No sign change found: the function value at %g is complex.'), point);
  else
    message = sprintf(_('No sign change found: the function value at %g is not finite.'), point);
  end
  [exitflag, output] = finishLocal(ctx, flag, output, message, x, ...
    valuesLocal(output, NaN, 'search', [], [], [], []));
end
%=============================================================================
function [bracket, x, fval, exitflag, output] = endpointsLocal(ctx, x0, output)
  bracket = [];
  exitflag = 1;
  a = x0(1);
  b = x0(2);
  fa = valueLocal(ctx, a);
  fb = valueLocal(ctx, b);
  output.funcCount = 2;
  if ~isreal(fa) || ~isreal(fb) || ~isfinite(fa) || ~isfinite(fb)
    error('Nelson:fzero:endpointValuesNotFinite', 'Function values at the interval endpoints must be finite and real.');
  end
  x = a;
  fval = fa;
  if fa ~= 0 && fb == 0
    x = b;
    fval = fb;
  end
  if fval == 0
    [exitflag, output] = finishLocal(ctx, 1, output, _('Zero found.'), x, ...
      valuesLocal(output, fval, '', [], [], [], []));
    return
  end
  if (fa > 0) == (fb > 0)
    error('Nelson:fzero:endpointsSameSign', 'The function must have opposite signs at the two interval endpoints.');
  end
  bracket = struct('a', a, 'b', b, 'fa', fa, 'fb', fb);
end
%=============================================================================
function [x, fval, exitflag, output] = brentLocal(ctx, bracket, output)
  % Brent-Dekker steps: b is the best point, c the previous one, a is on the other side of the zero
  procedure = 'initial';
  if strcmp(ctx.level, 'iter')
    fprintf('\n%s\n', sprintf(_('Search for a zero in [%g, %g]:'), bracket.a, bracket.b));
    fprintf(' Evals            x           f(x)  Step\n');
  end
  s = struct('a', bracket.a, 'b', bracket.b, 'c', bracket.a, 'fa', bracket.fa, 'fb', bracket.fb, ...
    'fc', bracket.fa, 'd', bracket.b - bracket.a, 'e', bracket.b - bracket.a);
  unchanged = 0;
  converged = false;
  while ~converged
    s = arrangeLocal(s);
    % a step is reported once b is again the best point, so a worse new point shows the previous one
    zeroRowLocal(ctx, output, s.b, s.fb, procedure);
    values = valuesLocal(output, s.fb, procedure, bracket.a, bracket.b, bracket.fa, bracket.fb);
    if optimOutputStop(ctx.outputFcn, s.b, values, 'iter')
      x = double(s.b);
      fval = s.fb;
      [exitflag, output] = finishLocal(ctx, -1, output, _('Stopped by output function.'));
      return
    end
    m = 0.5 * (s.a - s.b);
    tol = 2 * ctx.tolX * max(abs(s.b), 1);
    % a tolerance below eps can leave b in place for ever: stop after two steps without move
    converged = abs(m) <= tol || s.fb == 0 || unchanged >= 2;
    if ~converged
      [s, procedure] = stepLocal(s, m, tol);
      s.fb = valueLocal(ctx, s.b);
      output.funcCount = output.funcCount + 1;
      output.iterations = output.iterations + 1;
      if s.b == s.c
        unchanged = unchanged + 1;
      else
        unchanged = 0;
      end
    end
  end
  x = double(s.b);
  fval = s.fb;
  if abs(fval) <= max(abs(bracket.fa), abs(bracket.fb))
    exitflag = 1;
    message = sprintf(_('Zero found; the sign change was bracketed in [%g, %g].'), bracket.a, bracket.b);
  else
    exitflag = -5;
    fmt = _('The sign changes in [%g, %g] but |f(x)| grew as the interval shrank: x may be a singular point.');
    message = sprintf(fmt, bracket.a, bracket.b);
  end
  [exitflag, output] = finishLocal(ctx, exitflag, output, message, x, ...
    valuesLocal(output, fval, procedure, bracket.a, bracket.b, bracket.fa, bracket.fb));
end
%=============================================================================
function s = arrangeLocal(s)
  % a moves to c when the zero is no longer between a and b, then b takes the smaller value
  if (s.fa > 0) == (s.fb > 0)
    s.a = s.c;
    s.fa = s.fc;
    s.d = s.b - s.c;
    s.e = s.d;
  end
  if abs(s.fa) < abs(s.fb)
    s.c = s.b;
    s.b = s.a;
    s.a = s.c;
    s.fc = s.fb;
    s.fb = s.fa;
    s.fa = s.fc;
  end
end
%=============================================================================
function [s, procedure] = stepLocal(s, m, tol)
  % interpolation when it stays inside and the steps shrink fast enough, bisection otherwise
  procedure = 'bisection';
  d = m;
  e = m;
  if abs(s.e) >= tol && abs(s.fc) > abs(s.fb)
    [num, den] = interpolationLocal(s, m);
    if 2 * num < 3 * m * den - abs(tol * den) && num < abs(0.5 * s.e * den)
      e = s.d;
      d = num / den;
      procedure = 'interpolation';
    end
  end
  s.c = s.b;
  s.fc = s.fb;
  s.d = d;
  s.e = e;
  if abs(d) > tol
    s.b = s.b + d;
  else
    s.b = s.b + sign(m) * tol;
  end
end
%=============================================================================
function [num, den] = interpolationLocal(s, m)
  % secant step when a equals c, inverse quadratic step otherwise, as num / den with num >= 0
  t = s.fb / s.fc;
  if s.a == s.c
    num = 2 * m * t;
    den = 1 - t;
  else
    q = s.fc / s.fa;
    r = s.fb / s.fa;
    num = t * (2 * m * q * (q - r) - (s.b - s.c) * (r - 1));
    den = (q - 1) * (r - 1) * (t - 1);
  end
  if num > 0
    den = -den;
  else
    num = -num;
  end
end
%=============================================================================
function value = valueLocal(ctx, x)
  value = optimScalarValue(ctx.fun, x, ctx.extra, ctx.check);
end
%=============================================================================
function values = valuesLocal(output, fval, procedure, a, b, fa, fb)
  values = struct('funccount', output.funcCount, 'fval', fval, ...
    'intervaliteration', output.intervaliterations, 'iteration', output.iterations, ...
    'procedure', procedure, 'intervala', a, 'intervalb', b, 'fvala', fa, 'fvalb', fb);
end
%=============================================================================
function searchRowLocal(ctx, output, a, fa, b, fb, procedure)
  if ~strcmp(ctx.level, 'iter')
    return
  end
  if strcmp(procedure, 'initial interval')
    fprintf(' Evals            a           f(a)              b           f(b)  Step\n');
  end
  fprintf('%6d %12.6g %14.6g %14.6g %14.6g  %s\n', output.funcCount, a, fa, b, fb, procedure);
end
%=============================================================================
function zeroRowLocal(ctx, output, x, fx, procedure)
  if strcmp(ctx.level, 'iter')
    fprintf('%6d %12.6g %14.6g  %s\n', output.funcCount, x, fx, procedure);
  end
end
%=============================================================================
function [exitflag, output] = finishLocal(ctx, exitflag, output, message, x, values)
  % sets the message, calls the output function with 'done' (not after a stop) and prints
  output.message = message;
  if nargin > 4
    optimOutputStop(ctx.outputFcn, x, values, 'done');
  end
  printed = strcmp(ctx.level, 'final') || (strcmp(ctx.level, 'notify') && exitflag < 0 && exitflag ~= -5);
  if strcmp(ctx.level, 'iter')
    fprintf('\n%s\n', message);
  elseif printed
    fprintf('%s\n', message);
  end
end
%=============================================================================
