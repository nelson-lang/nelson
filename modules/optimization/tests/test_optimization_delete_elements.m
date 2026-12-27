%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
e = [];
x = optimvar('x', 2, 3);
v = struct('x', ones(2, 3));
base = 2 * x + [1 2 3; 4 5 6];
%=============================================================================
R = base;
R(:, 2) = [];
asserts.isequal(evaluate(R, v), [3 5; 6 8]);
R = base;
R(1, :) = [];
asserts.isequal(evaluate(R, v), [6 7 8]);
R = base;
R(2) = [];
asserts.isequal(evaluate(R, v), [3 4 7 5 8]);
R = base;
R([]) = [];
asserts.isequal(evaluate(R, v), [3 6 4 7 5 8]);
R = base;
R(:) = [];
asserts.isequal(evaluate(R, v), []);
%=============================================================================
R = base;
asserts.checkerror('R(1, 2) = [];', _('Statement A(...) = [] can only contain one non-colon index.'));
asserts.checkerror('R(9) = [];', _('Index exceeds array bounds.'));
asserts.checkerror('R(1) = e;', _('An empty value cannot be assigned to elements of an OptimizationExpression.'));
asserts.isequal(evaluate(R, v), evaluate(base, v));
%=============================================================================
% both sides of a constraint, a scalar side is repeated
C = 2 * x >= [1 2 3; 4 5 1];
C(1, :) = [];
asserts.isequal(residual(C, v), [2 3 -1]);
C = x <= 0;
C(3) = [];
asserts.isequal(residual(C, v), ones(1, 5));
asserts.checkerror('C(1) = e;', _('An empty value cannot be assigned to elements of an OptimizationConstraint.'));
asserts.checkerror('C(9) = [];', _('Index exceeds array bounds.'));
%=============================================================================
asserts.checkerror('x(2) = [];', _('Illegal assignment into an OptimizationVariable.'));
asserts.checkerror('x(2) = 5;', _('Illegal assignment into an OptimizationVariable.'));
x.LowerBound = 0;
asserts.isequal(x.LowerBound, 0);
%=============================================================================
% a problem uses the remaining elements
y = optimvar('y', 1, 2, 'LowerBound', 0);
bounds = y <= [4 1];
bounds(2) = [];
problem = optimproblem('Objective', -y(1) + y(2));
problem.Constraints.c = bounds;
asserts.isequal(residual(problem.Constraints.c, struct('y', [4 0])), 0);
if ~iswasm()
  % The linear solver requires the HiGHS backend.
  sol = solve(problem);
  asserts.isapprox(sol.y, [4 0], 1e-6);
end
%=============================================================================
