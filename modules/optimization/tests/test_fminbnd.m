%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% expected values come from the reference implementation
%=============================================================================
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fminbnd(@(x) optimTestScalarLog(@(t) (t - 1.5) .^ 2, x), -2, 4);
asserts.isequal(optimTestScalarLog('points'), [0.29179606750063058, 1.7082039324993687, 2.5835921350012616, ...
  1.5, 1.4999666443149249, 1.5000333556850751]);
asserts.isequal([x, fval, exitflag, output.iterations, output.funcCount], [1.5, 0, 1, 5, 6]);
asserts.isequal(fieldnames(output), {'iterations'; 'funcCount'; 'algorithm'; 'message'});
asserts.isequal(output.algorithm, 'golden section search, parabolic interpolation');
asserts.isequal(output.message, sprintf(_('Optimization converged: the interval around x is within TolX = %g.'), 1e-4));
%=============================================================================
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fminbnd(@(x) optimTestScalarLog(@(t) t .* t .* t - 2 * t, x), 0, 2);
asserts.isequal(optimTestScalarLog('points'), [0.76393202250021019, 1.2360679774997896, 0.47213595499957939, ...
  0.78647450843757882, 0.82391735975149216, 0.81669984718501121, 0.81644973860225367, 0.81649681520427042, ...
  0.81653016070435436]);
asserts.isequal([x, fval], [0.81649681520427042, -1.0886621079035002]);
asserts.isequal([exitflag, output.iterations, output.funcCount], [1, 8, 9]);
%=============================================================================
[x, fval, exitflag, output] = fminbnd(@(t) abs(t - 0.3), 0, 1);
asserts.isequal([x, fval, exitflag, output.funcCount], [0.29999278971096544, 7.2102890345537851e-06, 1, 14]);
[x, fval, exitflag, output] = fminbnd(@(t) 1 ./ ((t - 0.3) .^ 2 + 0.01) + 1 ./ ((t - 0.9) .^ 2 + 0.04) - 6, 0.3, 1);
asserts.isequal([x, fval, exitflag, output.funcCount], [0.63701872531766668, 11.252754154539979, 1, 9]);
[x, fval, exitflag, output] = fminbnd(@(t) (t .* t - 2) ./ (t .* t + 3) + t / 7, -4, 4);
asserts.isequal([x, fval, exitflag, output.funcCount], [-0.13001357229181329, -0.67590180106798325, 1, 11]);
[x, fval, exitflag, output] = fminbnd(@(t) (t + 3.7) .* (t + 3.7) .* (t + 3.7) .* (t + 3.7) - t, -10, -1);
asserts.isequal([x, fval, exitflag, output.funcCount], [-3.0700390747542841, 3.2275296062898042, 1, 14]);
[x, fval, exitflag, output] = fminbnd(@(t) (t - 100) .^ 2, 0, 1000);
asserts.isequal([x, exitflag, output.funcCount], [99.999999999999886, 1, 6]);
[x, fval, exitflag, output] = fminbnd(@(t) (t - 1e6 - 0.5) .^ 2, 1e6, 1e6 + 1);
asserts.isequal([x, fval, exitflag, output.funcCount], [1000000.5, 0, 1, 6]);
%=============================================================================
% minimum on a bound, flat and step functions
[x, fval, exitflag, output] = fminbnd(@(t) t, 0, 1);
asserts.isequal([x, fval], [6.6106961351896086e-05, 6.6106961351896086e-05]);
asserts.isequal([exitflag, output.iterations, output.funcCount], [1, 19, 20]);
[x, fval, exitflag, output] = fminbnd(@(t) -t, 0, 1);
asserts.isequal([x, exitflag, output.funcCount], [0.9999338930386481, 1, 20]);
[x, fval, exitflag, output] = fminbnd(@(t) 5, -3, 3);
asserts.isequal([x, fval, exitflag, output.funcCount], [2.9999421307459291, 5, 1, 24]);
[x, fval, exitflag, output] = fminbnd(@(t) double(t > 0.3), 0, 1);
asserts.isequal([x, fval, exitflag, output.funcCount], [0.9999338930386481, 1, 1, 20]);
%=============================================================================
% NaN and Inf values are never accepted as a better point
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fminbnd(@(x) optimTestScalarLog(@(t) (t - 0.5) .^ 2 + 0 ./ (t < 0.7), x), 0, 1);
asserts.isequal(optimTestScalarLog('points'), [0.3819660112501051, 0.61803398874989479, 0.76393202250021019, ...
  0.52786404500042061, 0.5, 0.50003334078391393, 0.49996665921608607]);
asserts.isequal([x, fval, exitflag, output.funcCount], [0.5, 0, 1, 7]);
[x, fval, exitflag, output] = fminbnd(@(t) NaN, 0, 1);
asserts.isequal([x, exitflag, output.iterations, output.funcCount], [0.3819660112501051, 1, 19, 20]);
asserts.istrue(isnan(fval));
[x, fval, exitflag, output] = fminbnd(@(t) (t - 0.2) .^ 2 + 1 ./ (t < 0.8) - 1, 0, 1);
asserts.isequal([x, fval, exitflag, output.funcCount], [0.20000000000000034, 0, 1, 6]);
[x, fval, exitflag, output] = fminbnd(@(t) Inf, 0, 1);
asserts.isequal([x, fval, exitflag, output.funcCount], [0.9999338930386481, Inf, 1, 20]);
[x, fval, exitflag, output] = fminbnd(@(t) -1 ./ (t > 0.5), 0, 1);
asserts.isequal([x, fval, exitflag, output.funcCount], [6.6106961351896086e-05, -Inf, 1, 20]);
% FunValCheck does not reject Inf
[x, fval, exitflag] = fminbnd(@(t) (t - 0.2) .^ 2 + 1 ./ (t < 0.8) - 1, 0, 1, optimset('FunValCheck', 'on'));
asserts.isequal([x, exitflag], [0.20000000000000034, 1]);
%=============================================================================
% TolX: tol1 = sqrt(eps) * abs(x) + TolX / 3
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fminbnd(@(x) optimTestScalarLog(@(t) (t - 1.5) .^ 2, x), -2, 4, optimset('TolX', 1e-8));
asserts.isequal(optimTestScalarLog('points'), [0.29179606750063058, 1.7082039324993687, 2.5835921350012616, ...
  1.5, 1.4999999743149248, 1.5000000256850752]);
asserts.isequal(output.message, sprintf(_('Optimization converged: the interval around x is within TolX = %g.'), 1e-8));
[x, fval, exitflag, output] = fminbnd(@(t) (t - 1.5) .^ 2, -2, 4, optimset('TolX', 1));
asserts.isequal([x, fval, exitflag, output.funcCount], [1.3748705737118132, 0.015657373323210773, 1, 5]);
[x, fval, exitflag, output] = fminbnd(@(t) (t - 0.25) .^ 2, 0, 1, struct('TolX', 1e-3));
asserts.isequal([x, exitflag, output.funcCount], [0.24999999999999997, 1, 6]);
%=============================================================================
% MaxFunEvals and MaxIter are tested after each step, before convergence
[x, fval, exitflag, output] = fminbnd(@(t) (t - 1.5) .^ 2, -2, 4, optimset('MaxFunEvals', 6, 'Display', 'off'));
asserts.isequal([x, fval, exitflag, output.iterations, output.funcCount], [1.5, 0, 0, 5, 6]);
fmt = _('Stopped: maximum number of function evaluations reached (MaxFunEvals). Current function value: %g.');
asserts.isequal(output.message, sprintf(fmt, 0));
[x, fval, exitflag, output] = fminbnd(@(t) (t - 1.5) .^ 2, -2, 4, optimset('MaxIter', 5, 'Display', 'off'));
asserts.isequal([x, exitflag, output.iterations, output.funcCount], [1.5, 0, 5, 6]);
fmt = _('Stopped: maximum number of iterations reached (MaxIter). Current function value: %g.');
asserts.isequal(output.message, sprintf(fmt, 0));
[x, fval, exitflag, output] = fminbnd(@sin, 0, 2 * pi, optimset('MaxFunEvals', 1, 'Display', 'off'));
asserts.isequal([x, exitflag, output.iterations, output.funcCount], [3.8832220774509327, 0, 1, 2]);
[x, fval, exitflag, output] = fminbnd(@sin, 0, 2 * pi, optimset('MaxIter', 0, 'Display', 'off'));
asserts.isequal([x, exitflag, output.iterations, output.funcCount], [3.8832220774509327, 0, 1, 2]);
%=============================================================================
% equal and reversed bounds
[x, fval, exitflag, output] = fminbnd(@sin, 1, 1);
asserts.isequal([x, fval, exitflag, output.iterations, output.funcCount], [1, sin(1), 1, 0, 1]);
[x, fval, exitflag, output] = fminbnd(@sin, 2, 1, optimset('Display', 'off'));
asserts.isequal({x, fval, exitflag, output.funcCount, output.iterations}, {[], [], -2, 0, 0});
asserts.isequal(output.message, _('The lower bound is greater than the upper bound.'));
%=============================================================================
% extra arguments, problem structure, function name
[x, fval, exitflag, output] = fminbnd(@(x, p) (x - p) .^ 2, 0, 5, [], 3);
asserts.isequal([x, fval, exitflag, output.funcCount], [3, 0, 1, 6]);
problem = struct('objective', @(t) (t - 1.5) .^ 2, 'x1', -2, 'x2', 4, 'solver', 'fminbnd', 'options', optimset());
[x, fval, exitflag, output] = fminbnd(problem);
asserts.isequal([x, output.funcCount], [1.5, 6]);
x = fminbnd('sin', 0, 2 * pi);
asserts.isapprox(x, 4.7123910812000886, 1e-13);
% a single function value makes x single
x = fminbnd(@(t) single((t - 0.3) .^ 2), 0, 1);
asserts.isequal(class(x), 'single');
%=============================================================================
% errors
msg = _('Bounds must be finite real scalars of type double.');
asserts.checkerror('fminbnd(@sin, -Inf, 1)', msg, 'Nelson:fminbnd:invalidBounds');
asserts.checkerror('fminbnd(@sin, NaN, 1)', msg, 'Nelson:fminbnd:invalidBounds');
asserts.checkerror('fminbnd(@sin, single(0), single(1))', msg, 'Nelson:fminbnd:invalidBounds');
asserts.checkerror('fminbnd(@sin, int8(0), int8(3))', msg, 'Nelson:fminbnd:invalidBounds');
asserts.checkerror('fminbnd(@sin, false, true)', msg, 'Nelson:fminbnd:invalidBounds');
asserts.checkerror('fminbnd(@sin, [0, 1], [2, 3])', msg, 'Nelson:fminbnd:invalidBounds');
asserts.checkerror('fminbnd(@sin, 0, 1i)', msg, 'Nelson:fminbnd:invalidBounds');
msg = _('Function must return a scalar of type double or single.');
asserts.checkerror('fminbnd(@(t) [t; t], 0, 1)', msg, 'Nelson:optimization:valueNotFloatScalar');
asserts.checkerror('fminbnd(@(t) [], 0, 1)', msg, 'Nelson:optimization:valueNotFloatScalar');
asserts.checkerror('fminbnd(@(t) t > 0.5, 0, 1)', msg, 'Nelson:optimization:valueNotFloatScalar');
opts = optimset('FunValCheck', 'on');
msg = sprintf(_('Function returned NaN at x = %g.'), 0.763932);
asserts.checkerror('fminbnd(@(t) (t - 0.5) .^ 2 + 0 ./ (t < 0.7), 0, 1, opts)', msg, 'Nelson:optimization:valueNaN');
msg = sprintf(_('Function returned a complex value at x = %g.'), -0.236068);
asserts.checkerror('fminbnd(@(t) sqrt(t), -1, 1, opts)', msg, 'Nelson:optimization:valueComplex');
%=============================================================================
% output function: the trial point of each step is reported, the best one at the end
optimTestScalarTrace('reset');
[x, fval, exitflag, output] = fminbnd(@sin, 0, 2 * pi, optimset('OutputFcn', @optimTestScalarTrace));
calls = optimTestScalarTrace('calls');
asserts.isequal(numel(calls), 11);
asserts.isequal({calls([1, 2, 11]).state}, {'init', 'iter', 'done'});
asserts.isequal({calls(1:5).procedure}, {'initial', 'initial', 'golden', 'golden', 'parabolic'});
asserts.isequal([calls(2:5).x], [2.3999632297286531, 3.8832220774509327, 4.7999264594573061, 5.0898390335975296]);
asserts.isequal([calls(2:10).funccount], 1:9);
asserts.isequal(calls(11).x, x);
stopAt4 = @(x, v, state) strcmp(state, 'iter') && v.funccount >= 4;
[x, fval, exitflag, output] = fminbnd(@sin, 0, 2 * pi, optimset('OutputFcn', stopAt4, 'Display', 'off'));
asserts.isequal([x, exitflag, output.iterations, output.funcCount], [5.0898390335975296, -1, 3, 4]);
asserts.isequal(output.message, _('Stopped by output function.'));
[x, fval, exitflag, output] = fminbnd(@sin, 0, 2 * pi, optimset('OutputFcn', @(x, v, state) true, 'Display', 'off'));
asserts.isequal({x, fval, exitflag, output.funcCount}, {[], [], -1, 0});
%=============================================================================
% display: notify prints exit flags 0, -1 and -2, final prints the result
txt = evalc('fminbnd(@sin, 0, 2 * pi);');
asserts.isequal(txt, '');
txt = evalc('fminbnd(@sin, 2, 1);');
asserts.isequal(strtrim(txt), _('The lower bound is greater than the upper bound.'));
txt = evalc('fminbnd(@(t) (t - 1.5) .^ 2, -2, 4, optimset(''MaxIter'', 2));');
fmt = _('Stopped: maximum number of iterations reached (MaxIter). Current function value: %g.');
asserts.isequal(strtrim(txt), sprintf(fmt, (1.7082039324993687 - 1.5) ^ 2));
txt = evalc('fminbnd(@(t) (t - 1.5) .^ 2, -2, 4, optimset(''Display'', ''final''));');
asserts.isequal(strtrim(txt), sprintf(_('Optimization converged: the interval around x is within TolX = %g.'), 1e-4));
txt = evalc('fminbnd(@(t) (t - 1.5) .^ 2, -2, 4, optimset(''Display'', ''iter''));');
lines = strsplit(strtrim(txt), newline);
asserts.isequal(numel(lines), 8);
asserts.istrue(endsWith(lines{2}, 'initial'));
asserts.istrue(endsWith(lines{3}, 'golden'));
asserts.istrue(endsWith(lines{5}, 'parabolic'));
%=============================================================================
