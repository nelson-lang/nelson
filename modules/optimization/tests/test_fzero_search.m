%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% search failures, singular points, errors, output function and display; values from the reference
%=============================================================================
% NaN met during the search: exitflag -3, x and fval NaN
optimTestScalarLog('reset');
nanLeft = @(t) (t - 1) + 0 ./ (t >= -0.05);
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(nanLeft, x), 0, optimset('Display', 'off'));
asserts.isequal(optimTestScalarLog('points'), [0, -0.028284271247461905, 0.028284271247461905, ...
  -0.040000000000000008, 0.040000000000000008, -0.056568542494923817]);
counts = [output.intervaliterations, output.iterations, output.funcCount];
asserts.isequal([x, fval, exitflag, counts], [NaN, NaN, -3, 3, 0, 6]);
fmt = _('No sign change found: the function value at %g is not finite.');
asserts.isequal(output.message, sprintf(fmt, -0.0565685));
%=============================================================================
% Inf on the right point: that last evaluation is not counted
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(@(t) exp(1000 * t) + 1, x), 0, optimset('Display', 'off'));
asserts.isequal(numel(optimTestScalarLog('points')), 23);
asserts.isequal([exitflag, output.intervaliterations, output.funcCount], [-3, 11, 22]);
% FunValCheck does not reject Inf
[x, fval, exitflag, output] = fzero(@(t) exp(1000 * t) + 1, 0, optimset('Display', 'off', 'FunValCheck', 'on'));
asserts.isequal([exitflag, output.funcCount], [-3, 22]);
%=============================================================================
% complex value during the search: exitflag -4
[x, fval, exitflag, output] = fzero(@(t) sqrt(t + 0.1) + 1, 0, optimset('Display', 'off'));
asserts.isequal([x, fval, exitflag, output.intervaliterations, output.funcCount], [NaN, NaN, -4, 5, 10]);
[x, fval, exitflag, output] = fzero(@(t) sqrt(t) - 2, 1, optimset('Display', 'off'));
asserts.isequal([exitflag, output.intervaliterations, output.funcCount], [-4, 12, 24]);
asserts.isequal(output.message, sprintf(_('No sign change found: the function value at %g is complex.'), -0.28));
%=============================================================================
% no sign change up to infinity: exitflag -6
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(@(t) 1, x), 0, optimset('Display', 'off'));
points = optimTestScalarLog('points');
asserts.isequal(points(end - 2:end), [-1.6270860878766679e+308, 1.6270860878766679e+308, -Inf]);
asserts.isequal([x, fval, exitflag, output.intervaliterations, output.funcCount], [NaN, NaN, -6, 2060, 4120]);
msg = _('No sign change found before the search reached infinity; the function may have no zero.');
asserts.isequal(output.message, msg);
[x, fval, exitflag, output] = fzero(@(t) 1, 1e308, optimset('Display', 'off'));
asserts.isequal([exitflag, output.intervaliterations, output.funcCount], [-6, 11, 22]);
% NaN at infinity is reported as a non finite value
[x, fval, exitflag, output] = fzero(@(t) 1 + 0 * t, 0, optimset('Display', 'off'));
asserts.isequal([exitflag, output.funcCount], [-3, 4120]);
%=============================================================================
% sign change across a pole: exitflag -5
[x, fval, exitflag, output] = fzero(@(t) 1 ./ t, 1);
asserts.isequal(x, 2.6772882567848302e-16);
asserts.isequal(fval, 3735122646826626.5);
asserts.isequal([exitflag, output.intervaliterations, output.iterations, output.funcCount], [-5, 12, 67, 91]);
fmt = _('The sign changes in [%g, %g] but |f(x)| grew as the interval shrank: x may be a singular point.');
asserts.isequal(output.message, sprintf(fmt, -0.28, 1.9051));
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(@(t) 1 ./ t, x), [-1, 2]);
points = optimTestScalarLog('points');
asserts.isequal(points(1:6), [-1, 2, 1, 0, -0.99999999999999956, -0.49999999999999978]);
asserts.isequal([x, fval], [-8.8817841970012484e-16, -1125899906842624.5]);
asserts.isequal([exitflag, output.iterations, output.funcCount], [-5, 53, 55]);
%=============================================================================
% errors
msg = _('Start point must be of type double.');
asserts.checkerror('fzero(@(t) t - 0.3, single(0))', msg, 'Nelson:fzero:startNotDouble');
asserts.checkerror('fzero(@(t) t - 0.3, int8(0))', msg, 'Nelson:fzero:startNotDouble');
msg = _('Start point must be a scalar or a two-element vector.');
asserts.checkerror('fzero(@(t) t, [])', msg, 'Nelson:fzero:startSize');
asserts.checkerror('fzero(@(t) t, [0, 1, 2])', msg, 'Nelson:fzero:startSize');
asserts.checkerror('fzero(@(t) t, Inf)', _('Start point must be finite.'), 'Nelson:fzero:startNotFinite');
asserts.checkerror('fzero(@(t) t, NaN)', _('Start point must be finite.'), 'Nelson:fzero:startNotFinite');
msg = _('Function value at the start point must be finite and real.');
asserts.checkerror('fzero(@(t) 1 ./ t - 1, 0)', msg, 'Nelson:fzero:startValueNotFinite');
asserts.checkerror('fzero(@(t) sqrt(t - 1), 0)', msg, 'Nelson:fzero:startValueNotFinite');
msg = _('Function values at the interval endpoints must be finite and real.');
asserts.checkerror('fzero(@(t) 1 ./ t, [0, 1])', msg, 'Nelson:fzero:endpointValuesNotFinite');
asserts.checkerror('fzero(@(t) sqrt(t), [-1, 1])', msg, 'Nelson:fzero:endpointValuesNotFinite');
msg = _('The function must have opposite signs at the two interval endpoints.');
asserts.checkerror('fzero(@(t) cos(t) - t, [1, 2])', msg, 'Nelson:fzero:endpointsSameSign');
asserts.checkerror('fzero(@(t) t, [1, 1])', msg, 'Nelson:fzero:endpointsSameSign');
msg = _('Function must return a scalar of type double or single.');
asserts.checkerror('fzero(@(t) [t; t], 1)', msg, 'Nelson:optimization:valueNotFloatScalar');
asserts.checkerror('fzero(@(t) t > 0.5, 0)', msg, 'Nelson:optimization:valueNotFloatScalar');
asserts.checkerror('fzero(@(t) int8(t), 0.5)', msg, 'Nelson:optimization:valueNotFloatScalar');
opts = optimset('FunValCheck', 'on');
fmt = _('Function returned NaN at x = %g.');
id = 'Nelson:optimization:valueNaN';
asserts.checkerror('fzero(@(t) (t - 1) + 0 ./ (t >= -0.05), 0, opts)', sprintf(fmt, -0.0565685), id);
asserts.checkerror('fzero(@(t) 0 ./ t, 0, opts)', sprintf(fmt, 0), id);
fmt = _('Function returned a complex value at x = %g.');
id = 'Nelson:optimization:valueComplex';
asserts.checkerror('fzero(@(t) sqrt(t + 0.1) + 1, 0, opts)', sprintf(fmt, -0.113137), id);
%=============================================================================
% output function: x0 is reported during the search, then the best point of each step
optimTestScalarTrace('reset');
[x, fval, exitflag, output] = fzero(@(t) cos(t) - t, 0.5, optimset('OutputFcn', @optimTestScalarTrace));
calls = optimTestScalarTrace('calls');
asserts.isequal(numel(calls), 19);
asserts.isequal({calls([1, 2, 3, 13, 14, 19]).state}, {'init', 'iter', 'iter', 'iter', 'iter', 'done'});
asserts.isequal({calls([2, 3, 13, 14]).procedure}, {'initial interval', 'search', 'initial', 'interpolation'});
asserts.isequal([calls(2:12).x], 0.5 * ones(1, 11));
asserts.isequal([calls(2:13).funccount], [1:2:21, 21]);
asserts.isequal(calls(13).x, 0.82000000000000006);
asserts.isapprox([calls(14:18).x], [0.72635479855915164, 0.73886572291537589, 0.73908516932195567, ...
  0.73908513321341118, 0.73908513321516067], 1e-14);
asserts.isequal(calls(19).x, x);
asserts.isequal([exitflag, output.intervaliterations, output.iterations, output.funcCount], [1, 10, 5, 26]);
%=============================================================================
% a worse last point is reported as the previous best one
optimTestScalarLog('reset');
optimTestScalarTrace('reset');
fzero(@(x) optimTestScalarLog(@(t) cos(t) - t, x), [0, 1], optimset('OutputFcn', @optimTestScalarTrace));
points = optimTestScalarLog('points');
calls = optimTestScalarTrace('calls');
asserts.istrue(numel(calls) >= 9 && numel(calls) <= 10);
asserts.isequal(calls(end).state, 'done');
asserts.isapprox(calls(end - 1).x, points(end - 1), 1e-12, 1e-12);
asserts.isequal(calls(2).x, 1);
%=============================================================================
% stop requested by the output function
stopAt6 = @(x, v, state) strcmp(state, 'iter') && v.funccount >= 6;
[x, fval, exitflag, output] = fzero(@(t) cos(t) - t, 5, optimset('OutputFcn', stopAt6, 'Display', 'off'));
counts = [output.intervaliterations, output.iterations, output.funcCount];
asserts.isequal([x, fval, exitflag, counts], [5, cos(5) - 5, -1, 3, 0, 7]);
asserts.isequal(output.message, _('Stopped by output function.'));
stopAt25 = @(x, v, state) strcmp(state, 'iter') && v.funccount >= 25;
[x, fval, exitflag, output] = fzero(@(t) cos(t) - t, 0.5, optimset('OutputFcn', stopAt25, 'Display', 'off'));
asserts.isapprox(x, 0.73908513321341118, 1e-14);
asserts.isequal([exitflag, output.iterations, output.funcCount], [-1, 4, 25]);
[x, fval, exitflag, output] = fzero(@sin, 3, optimset('OutputFcn', @(x, v, state) true, 'Display', 'off'));
asserts.isequal({x, fval, exitflag, output.funcCount}, {[], [], -1, 0});
%=============================================================================
% display: notify prints failures only, final prints the result, off prints nothing
txt = evalc('fzero(@(t) cos(t) - t, 0.5);');
asserts.isequal(txt, '');
txt = evalc('fzero(@tan, 1);');
asserts.isequal(txt, '');
txt = evalc('fzero(@(t) t .* t + 1, 0);');
fmt = _('No sign change found: the function value at %g is not finite.');
asserts.isequal(strtrim(txt), sprintf(fmt, -1.7162e+154));
txt = evalc('fzero(@(t) t .* t + 1, 0, optimset(''Display'', ''off''));');
asserts.isequal(txt, '');
txt = evalc('fzero(@(t) cos(t) - t, 0.5, optimset(''Display'', ''final''));');
asserts.isequal(strtrim(txt), sprintf(_('Zero found; the sign change was bracketed in [%g, %g].'), 0.18, 0.82));
txt = evalc('fzero(@(t) cos(t) - t, 0.5, optimset(''Display'', ''iter''));');
lines = strsplit(strtrim(txt), newline);
asserts.isequal(numel(lines), 22);
asserts.istrue(contains(lines{1}, sprintf(_('Search for a sign change around %g:'), 0.5)));
asserts.istrue(endsWith(lines{3}, 'initial interval'));
asserts.istrue(contains(lines{14}, sprintf(_('Search for a zero in [%g, %g]:'), 0.18, 0.82)));
asserts.istrue(endsWith(lines{16}, 'initial'));
asserts.istrue(endsWith(lines{20}, 'interpolation'));
asserts.istrue(contains(lines{22}, sprintf(_('Zero found; the sign change was bracketed in [%g, %g].'), 0.18, 0.82)));
%=============================================================================
