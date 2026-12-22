%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% the older names of the tolerances are used
for name = {'TolFun', 'FunctionTolerance'}
  options = optimset('Display', 'off');
  options.(name{1}) = 1e-10;
  options.StepTolerance = 1e-10;
  [x, fval, exitflag, output] = fsolve(@(x) x ^ 2 - 2, 0.7, options);
  asserts.isapprox(x, sqrt(2), 1e-14);
  asserts.isequal(exitflag, 1);
  asserts.isequal(output.iterations, 5);
end
[x, fval] = fsolve(@(x) x ^ 2 - 2, 0.7, optimset('Display', 'off'));
asserts.istrue(abs(fval) < 1e-6);
x = fzero(@(x) x ^ 3 - 2, 0.25, optimset('TolX', 1e-12));
asserts.isapprox(x, 2 ^ (1 / 3), 1e-11);
%=============================================================================
