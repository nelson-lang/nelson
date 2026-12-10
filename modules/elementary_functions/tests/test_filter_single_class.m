%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% filter returns single when one of its inputs is single (it was returning double); the
% recursion runs in double and the outputs are rounded once.
%=============================================================================
x = single([1 2 3 4]);
y = filter(single([1 1]) / 2, 1, x);
asserts.isequal(class(y), 'single');
asserts.isequal(y, single([0.5 1.5 2.5 3.5]));
%=============================================================================
y = filter([1 1] / 2, 1, x);
asserts.isequal(class(y), 'single');
asserts.isequal(y, single([0.5 1.5 2.5 3.5]));
%=============================================================================
y = filter(single(1), single([1 -0.5]), x);
asserts.isequal(class(y), 'single');
asserts.isequal(y, single([1 2.5 4.25 6.125]));
%=============================================================================
[y, zf] = filter(single([1 1]), 1, x);
asserts.isequal(class(y), 'single');
asserts.isequal(class(zf), 'single');
asserts.isequal(zf, single(4));
%=============================================================================
y = filter([1 1], 1, [1 2 3 4], single(1));
asserts.isequal(class(y), 'single');
asserts.isequal(y, single([2 3 5 7]));
%=============================================================================
y = filter([1 1] / 2, 1, [1 2 3 4]);
asserts.isequal(class(y), 'double');
%=============================================================================
rng(5);
z = single(1000 + rand(1e6, 1));
a = single([1 -0.999]);
y = filter(single(1), a, z);
% the reference uses the single coefficients, the pole is very sensitive to their rounding
yd = filter(1, double(a), double(z));
asserts.isequal(class(y), 'single');
asserts.istrue(max(abs(double(y) - yd) ./ abs(yd)) < 1e-6);
%=============================================================================
