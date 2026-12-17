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
% Exact iteration traces depend on the platform math library. The portable
% convergence and exit cases are exercised by test_fzero_portable on Linux.
skip_testsuite(isunix() && ~ismac(), 'Platform-dependent fzero iteration trace.');
%=============================================================================
[x, fval, exitflag, output] = fzero(@(x) x .^ 2 - 4, [0, 5], optimset('TolX', 1e-8));
asserts.isapprox(x, 2, 1e-6);
asserts.istrue(abs(fval) < 1e-7);
asserts.isequal(exitflag, 1);
asserts.isequal(fieldnames(output), {'intervaliterations'; 'iterations'; 'funcCount'; 'algorithm'; 'message'});
asserts.isequal(output.algorithm, 'bisection, interpolation');
%=============================================================================
% scalar start: steps x0/50 (1/50 at 0) grown by sqrt(2), left point first
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(@(t) cos(t) - t, x), 0);
points = optimTestScalarLog('points');
asserts.isapprox(x, 0.73908513321516056, 1e-14);
asserts.isapprox(fval, 0, 0, 1e-15);
asserts.isequal(exitflag, 1);
asserts.isequal([output.intervaliterations, output.iterations, output.funcCount], [11, 7, 30]);
asserts.isequal(numel(points), 30);
asserts.isequal(points(1:7), [0, -0.028284271247461905, 0.028284271247461905, -0.040000000000000008, ...
  0.040000000000000008, -0.056568542494923817, 0.056568542494923817]);
asserts.isequal(points(22:23), [-0.90509667991878118, 0.90509667991878118]);
asserts.isapprox(points(24:30), [0.61760954552665615, 0.73473678420948096, 0.73909932887946006, ...
  0.73908511955433465, 0.73908513321511782, 0.73908513321516056, 0.73908513321516101], 1e-14);
%=============================================================================
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(@(t) t .* t .* t - 2 * t - 5, x), 2);
asserts.isequal(optimTestScalarLog('points'), [2, 1.9434314575050762, 2.0565685424949236, 1.9199999999999999, ...
  2.0800000000000001, 1.8868629150101524, 2.1131370849898476, 2.0922019814637265, 2.0945270584037341, ...
  2.094551482117089, 2.0945514815423185, 2.0945514815423265, 2.0945514815423274]);
asserts.isequal(x, 2.0945514815423265);
asserts.isequal(fval, -8.8817841970012523e-16);
asserts.isequal([exitflag, output.intervaliterations, output.iterations, output.funcCount], [1, 3, 6, 13]);
%=============================================================================
% the left point changes sign first: the zero found is -2, not 2
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(@(t) t .* t - 4, x), 0);
points = optimTestScalarLog('points');
asserts.isequal(x, -2);
asserts.isequal(fval, 0);
asserts.isequal([exitflag, output.intervaliterations, output.iterations, output.funcCount], [1, 14, 8, 36]);
asserts.isequal(points(26:30), [-1.8101933598375624, 1.8101933598375624, -2.5600000000000009, ...
  0.84567802846716666, -1.0704315044642743]);
asserts.isequal(output.message, sprintf(_('Zero found; the sign change was bracketed in [%g, %g].'), -2.56, 1.81019));
%=============================================================================
% negative start: the step is negative and the first point lies on the right
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(@(t) t + 7, x), -5);
points = optimTestScalarLog('points');
asserts.isequal(points(1:5), [-5, -4.8585786437626908, -5.1414213562373092, -4.7999999999999998, -5.2000000000000002]);
asserts.isequal(points(end - 2:end), [-2.7372583002030475, -7.2627416997969529, -7]);
asserts.isequal([x, fval, exitflag, output.intervaliterations, output.funcCount], [-7, 0, 1, 9, 20]);
%=============================================================================
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(@(t) (t - 1) .* (t - 2) .* (t - 3), x), 2.4);
asserts.isequal([x, exitflag, output.intervaliterations, output.iterations, output.funcCount], [2, 1, 7, 5, 19]);
asserts.isequal(optimTestScalarLog('points'), [2.3999999999999999, 2.3321177490060911, 2.4678822509939087, ...
  2.3039999999999998, 2.496, 2.2642354980121828, 2.535764501987817, 2.2079999999999997, 2.5920000000000001, ...
  2.1284709960243657, 2.6715290039756341, 2.016, 2.7839999999999998, 1.8569419920487313, 2.1506939830813572, ...
  2.0001682532171916, 1.999996488875035, 2.0000000000000973, 2]);
%=============================================================================
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(@(t) t - 1e6 - 3, x), 1e6);
asserts.isequal(optimTestScalarLog('points'), [1000000, 971715.7287525381, 1028284.2712474619, 1000003]);
asserts.isequal([x, fval, exitflag, output.funcCount], [1000003, 0, 1, 4]);
%=============================================================================
[x, fval, exitflag, output] = fzero(@(t) t - 1e-20, 1e-10);
asserts.isequal(x, 1.0000002913829493e-20);
asserts.isequal([exitflag, output.intervaliterations, output.iterations, output.funcCount], [1, 12, 2, 26]);
%=============================================================================
[x, fval, exitflag, output] = fzero(@(t) (t .* t - 2) ./ (t + 3), 0.1);
asserts.isequal(x, 1.4142135623730949);
asserts.isequal(fval, -1.0060437801095398e-16);
asserts.isequal([exitflag, output.intervaliterations, output.iterations, output.funcCount], [1, 19, 7, 46]);
%=============================================================================
% value zero at the start point
[x, fval, exitflag, output] = fzero(@(t) t, 0);
counts = [output.funcCount, output.iterations, output.intervaliterations];
asserts.isequal([x, fval, exitflag, counts], [0, 0, 1, 1, 0, 0]);
asserts.isequal(output.message, _('Zero found.'));
%=============================================================================
% exact zero met during the search
[x, fval, exitflag, output] = fzero(@(t) max(t + 0.035, 0), 0);
asserts.isequal([x, fval, exitflag, output.funcCount, output.intervaliterations], [-0.040000000000000008, 0, 1, 4, 2]);
%=============================================================================
% TolX: the bracket tolerance is 2 * TolX * max(abs(x), 1)
[x, fval, exitflag, output] = fzero(@(t) cos(t) - t, 0, optimset('TolX', 1e-3));
asserts.isapprox(x, 0.73909932887946006, 1e-14);
asserts.isequal([exitflag, output.iterations, output.funcCount], [1, 4, 27]);
[x, fval, exitflag, output] = fzero(@(t) cos(t) - t, 0, optimset('TolX', 1));
asserts.isapprox(x, 0.90509667991878118, 1e-14);
asserts.isequal([exitflag, output.iterations, output.funcCount], [1, 0, 23]);
o = optimset('fzero');
asserts.isequal(o.TolX, eps);
asserts.isequal(o.MaxFunEvals, []);
asserts.isequal(o.MaxIter, []);
%=============================================================================
% MaxFunEvals and MaxIter do not limit the search
[x, fval, exitflag, output] = fzero(@(t) cos(t) - t, 0, optimset('MaxFunEvals', 5, 'MaxIter', 2));
asserts.isequal([exitflag, output.funcCount], [1, 30]);
%=============================================================================
% bracketing interval
optimTestScalarLog('reset');
[x, fval, exitflag, output] = fzero(@(x) optimTestScalarLog(@(t) cos(t) - t, x), [0, 1]);
asserts.isapprox(optimTestScalarLog('points'), [0, 1, 0.68507335732604513, 0.73629899761365403, 0.73909105828536981, ...
  0.73908512956477512, 0.7390851332151559, 0.73908513321516056, 0.73908513321516101], 1e-14);
asserts.isapprox(x, 0.73908513321516056, 1e-14);
asserts.isequal([exitflag, output.intervaliterations, output.iterations, output.funcCount], [1, 0, 7, 9]);
[x, fval, exitflag, output] = fzero(@(t) cos(t) - t, [1; 0]);
asserts.isapprox(x, 0.73908513321516056, 1e-14);
asserts.isequal([exitflag, output.funcCount], [1, 9]);
%=============================================================================
[x, fval, exitflag, output] = fzero(@(t) t - 1, [1, 2]);
asserts.isequal([x, fval, exitflag, output.funcCount, output.iterations], [1, 0, 1, 2, 0]);
[x, fval, exitflag, output] = fzero(@(t) t .* (t - 1), [0, 1]);
asserts.isequal([x, exitflag, output.funcCount], [0, 1, 2]);
%=============================================================================
% bisection on a step: the sign change is reached, exitflag 1
[x, fval, exitflag, output] = fzero(@(t) double(t > 0.3) - 0.5, [0, 1]);
asserts.isequal([x, fval, exitflag, output.iterations, output.funcCount], [0.29999999999999982, -0.5, 1, 50, 52]);
% a NaN value inside the bracket counts as a negative value
[x, fval, exitflag, output] = fzero(@(t) (double(t > 0.3) - 0.5) + 0 ./ (t ~= 0.5), [0, 1]);
asserts.isequal([x, fval, exitflag, output.funcCount], [0.50000000000000089, 0.5, 1, 52]);
%=============================================================================
% extra arguments are passed to the function
[x, fval, exitflag, output] = fzero(@(x, p) x - p, 0, [], 3);
asserts.isequal([x, fval, exitflag, output.intervaliterations, output.funcCount], [3, 0, 1, 15, 32]);
%=============================================================================
problem = struct('objective', @(t) cos(t) - t, 'x0', 0, 'solver', 'fzero', 'options', optimset());
[x, fval, exitflag, output] = fzero(problem);
asserts.isapprox(x, 0.73908513321516056, 1e-14);
asserts.isequal(output.funcCount, 30);
x = fzero('sin', 3);
asserts.isapprox(x, pi, 1e-15);
%=============================================================================
% function returning single values: x stays double
[x, fval] = fzero(@(t) single(t) - 0.3, [0, 1]);
asserts.isequal(class(x), 'double');
asserts.isequal(class(fval), 'single');
asserts.isequal(x, double(single(0.3)));
%=============================================================================
