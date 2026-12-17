%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Check the numerical result and exit conditions without requiring identical
% iteration traces from different platform math libraries.
%=============================================================================
[x, fval, exitflag, output] = fzero(@(t) t.^2 - 4, [0, 5]);
asserts.isapprox(x, 2, 1e-12, 1e-12);
asserts.istrue(abs(fval) < 1e-12);
asserts.isequal(exitflag, 1);
asserts.istrue(output.funcCount > 0);
%=============================================================================
[x, fval, exitflag] = fzero(@(t) cos(t) - t, 0);
asserts.isapprox(x, 0.7390851332151607, 1e-12, 1e-12);
asserts.istrue(abs(fval) < 1e-12);
asserts.isequal(exitflag, 1);
%=============================================================================
[x, fval, exitflag] = fzero(@(t) t.^3 - 2*t - 5, 2);
asserts.isapprox(x, 2.0945514815423265, 1e-12, 1e-12);
asserts.istrue(abs(fval) < 1e-12);
asserts.isequal(exitflag, 1);
%=============================================================================
[x, fval, exitflag] = fzero(@(t, p) t - p, 0, [], 3);
asserts.isapprox(x, 3, 1e-12, 1e-12);
asserts.istrue(abs(fval) < 1e-12);
asserts.isequal(exitflag, 1);
%=============================================================================
[~, ~, exitflag] = fzero(@(t) sqrt(t + 0.1) + 1, 0, optimset('Display', 'off'));
asserts.isequal(exitflag, -4);
[~, ~, exitflag] = fzero(@sin, 3, optimset('OutputFcn', @(x, v, state) true, 'Display', 'off'));
asserts.isequal(exitflag, -1);
%=============================================================================
