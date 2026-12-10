%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% 1 x k by k x 1 products of double data go through a threaded inner product (the BLAS xgemm
% reduced to one element was 40 times slower)
%=============================================================================
rng(3);
x = 1000 + rand(1e6, 1);
y = 1000 + rand(1e6, 1);
R = x' * y;
asserts.isequal(class(R), 'double');
asserts.isequal(size(R), [1 1]);
asserts.istrue(abs(R - sum(x .* y)) / abs(R) < 1e-13);
asserts.istrue(abs(x.' * y - R) / abs(R) < 1e-13);
%=============================================================================
z = complex(x, y);
w = complex(y, -x);
R = z.' * w;
asserts.istrue(abs(R - sum(z .* w)) / abs(R) < 1e-13);
R = z' * w;
asserts.istrue(abs(R - sum(conj(z) .* w)) / abs(R) < 1e-13);
%=============================================================================
asserts.isequal([1 2 3] * [4; 5; 6], 32);
asserts.isequal([1 + 2i, 3] * [2; 1i], 2 + 7i);
asserts.isequal(zeros(1, 0) * zeros(0, 1), 0);
asserts.isequal([1 NaN] * [0; 1], NaN);
asserts.isequal([1 Inf] * [1; 1], Inf);
%=============================================================================
