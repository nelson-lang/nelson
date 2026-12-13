%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, fval, exitflag, output] = fminbnd(fun, x1, x2, options, varargin)
  if nargin == 1 && isstruct(fun)
    problem = fun;
    fun = problem.objective;
    x1 = problem.x1;
    x2 = problem.x2;
    options = [];
    if isfield(problem, 'options')
      options = problem.options;
    end
  elseif nargin < 3
    error('Nelson:notEnoughInputs', 'Not enough input arguments.');
  elseif nargin < 4
    options = [];
  end
  if ~isBoundLocal(x1) || ~isBoundLocal(x2)
    error('Nelson:fminbnd:invalidBounds', 'Bounds must be finite real scalars of type double.');
  end
  opts = optimMergeOptions('fminbnd', options);
  ctx = struct('fun', fun, 'check', strcmpi(opts.FunValCheck, 'on'), ...
    'level', optimDisplayLevel(opts.Display), 'tolX', opts.TolX, ...
    'maxFunEvals', opts.MaxFunEvals, 'maxIter', opts.MaxIter);
  ctx.extra = varargin;
  ctx.outputFcn = opts.OutputFcn;
  x = [];
  fval = [];
  output = struct('iterations', 0, 'funcCount', 0, ...
    'algorithm', 'golden section search, parabolic interpolation', 'message', '');
  if x1 > x2
    [exitflag, output] = finishLocal(ctx.level, -2, output, _('The lower bound is greater than the upper bound.'));
    return
  end
  if optimOutputStop(ctx.outputFcn, [], valuesLocal(output, [], 'initial'), 'init')
    [exitflag, output] = finishLocal(ctx.level, -1, output, _('Stopped by output function.'));
    return
  end
  [x, fval, exitflag, output] = minimizeLocal(ctx, x1, x2, output);
end
%=============================================================================
function [x, fval, exitflag, output] = minimizeLocal(ctx, x1, x2, output)
  % golden section and parabolic steps on [a, b]: x is the best point, w the second best, v the previous w
  if strcmp(ctx.level, 'iter')
    fprintf('\n Evals            x           f(x)  Step\n');
  end
  golden = 0.5 * (3 - sqrt(5));
  x = x1 + golden * (x2 - x1);
  procedure = 'initial';
  [fval, output, stopped] = evaluateLocal(ctx, x, output, procedure);
  if stopped
    [exitflag, output] = finishLocal(ctx.level, -1, output, _('Stopped by output function.'));
    return
  end
  s = struct('a', x1, 'b', x2, 'x', x, 'w', x, 'v', x, 'fx', fval, 'fw', fval, 'fv', fval, 'd', 0, 'e', 0);
  [tol1, tol2, xm] = tolerancesLocal(s, ctx.tolX);
  exitflag = 1;
  message = sprintf(_('Optimization converged: the interval around x is within TolX = %g.'), ctx.tolX);
  while abs(s.x - xm) > tol2 - 0.5 * (s.b - s.a)
    [s, procedure] = stepLocal(s, xm, tol1, tol2, golden);
    u = s.x + (sign(s.d) + (s.d == 0)) * max(abs(s.d), tol1);
    output.iterations = output.iterations + 1;
    [fu, output, stopped] = evaluateLocal(ctx, u, output, procedure);
    if stopped
      x = u;
      fval = fu;
      [exitflag, output] = finishLocal(ctx.level, -1, output, _('Stopped by output function.'));
      return
    end
    s = updateLocal(s, u, fu);
    [tol1, tol2, xm] = tolerancesLocal(s, ctx.tolX);
    [exitflag, message] = limitsLocal(ctx, output, s.fx, exitflag, message);
    if exitflag == 0
      break
    end
  end
  x = s.x;
  fval = s.fx;
  optimOutputStop(ctx.outputFcn, x, valuesLocal(output, fval, procedure), 'done');
  [exitflag, output] = finishLocal(ctx.level, exitflag, output, message);
end
%=============================================================================
function [s, procedure] = stepLocal(s, xm, tol1, tol2, golden)
  % parabolic step when it falls inside [a, b] and is shorter than half the step before last
  procedure = 'golden';
  if abs(s.e) > tol1
    [p, q] = parabolaLocal(s);
    r = s.e;
    s.e = s.d;
    if abs(p) < abs(0.5 * q * r) && p > q * (s.a - s.x) && p < q * (s.b - s.x)
      s.d = p / q;
      procedure = 'parabolic';
      u = s.x + s.d;
      if u - s.a < tol2 || s.b - u < tol2
        s.d = tol1 * (sign(xm - s.x) + (xm == s.x));
      end
    end
  end
  if strcmp(procedure, 'golden')
    if s.x >= xm
      s.e = s.a - s.x;
    else
      s.e = s.b - s.x;
    end
    s.d = golden * s.e;
  end
end
%=============================================================================
function [p, q] = parabolaLocal(s)
  % the vertex of the parabola through x, w and v is at x + p / q, with q >= 0
  r = (s.x - s.w) * (s.fx - s.fv);
  q = (s.x - s.v) * (s.fx - s.fw);
  p = (s.x - s.v) * q - (s.x - s.w) * r;
  q = 2 * (q - r);
  if q > 0
    p = -p;
  end
  q = abs(q);
end
%=============================================================================
function s = updateLocal(s, u, fu)
  % u becomes the best point when its value is not larger, otherwise it shrinks [a, b]
  if fu <= s.fx
    if u >= s.x
      s.a = s.x;
    else
      s.b = s.x;
    end
    s.v = s.w;
    s.fv = s.fw;
    s.w = s.x;
    s.fw = s.fx;
    s.x = u;
    s.fx = fu;
    return
  end
  if u < s.x
    s.a = u;
  else
    s.b = u;
  end
  if fu <= s.fw || s.w == s.x
    s.v = s.w;
    s.fv = s.fw;
    s.w = u;
    s.fw = fu;
  elseif fu <= s.fv || s.v == s.x || s.v == s.w
    s.v = u;
    s.fv = fu;
  end
end
%=============================================================================
function [tol1, tol2, xm] = tolerancesLocal(s, tolX)
  tol1 = sqrt(eps) * abs(s.x) + tolX / 3;
  tol2 = 2 * tol1;
  xm = 0.5 * (s.a + s.b);
end
%=============================================================================
function [exitflag, message] = limitsLocal(ctx, output, fx, exitflag, message)
  % the limits are tested after each step, before convergence
  if output.funcCount >= ctx.maxFunEvals
    exitflag = 0;
    fmt = _('Stopped: maximum number of function evaluations reached (MaxFunEvals). Current function value: %g.');
    message = sprintf(fmt, fx);
  elseif output.iterations >= ctx.maxIter
    exitflag = 0;
    fmt = _('Stopped: maximum number of iterations reached (MaxIter). Current function value: %g.');
    message = sprintf(fmt, fx);
  end
end
%=============================================================================
function [value, output, stopped] = evaluateLocal(ctx, x, output, procedure)
  value = optimScalarValue(ctx.fun, x, ctx.extra, ctx.check);
  output.funcCount = output.funcCount + 1;
  if strcmp(ctx.level, 'iter')
    fprintf('%6d %12.6g %14.6g  %s\n', output.funcCount, x, value, procedure);
  end
  stopped = optimOutputStop(ctx.outputFcn, x, valuesLocal(output, value, procedure), 'iter');
end
%=============================================================================
function tf = isBoundLocal(value)
  tf = isa(value, 'double') && isscalar(value) && isreal(value) && isfinite(value);
end
%=============================================================================
function values = valuesLocal(output, fval, procedure)
  values = struct('funccount', output.funcCount, 'fval', fval, ...
    'iteration', output.iterations, 'procedure', procedure);
end
%=============================================================================
function [exitflag, output] = finishLocal(level, exitflag, output, message)
  output.message = message;
  printed = strcmp(level, 'final') || (strcmp(level, 'notify') && exitflag <= 0);
  if strcmp(level, 'iter')
    fprintf('\n%s\n', message);
  elseif printed
    fprintf('%s\n', message);
  end
end
%=============================================================================
