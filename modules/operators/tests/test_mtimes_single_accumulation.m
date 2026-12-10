%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Products of single data with a small result and a long inner dimension keep the single class
% but accumulate in double: the single xgemm was off by 4% for two columns of 1e7 values.
%=============================================================================
rng(3);
tolerance = 1e-6;
relativeError = @(a, b) max(abs(double(a(:)) - double(b(:))) ./ abs(double(b(:))));
x = single(1000 + rand(1e7, 1));
y = single(1000 + rand(1e7, 1));
xd = double(x);
yd = double(y);
%=============================================================================
R = x' * y;
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, xd' * yd) < tolerance);
%=============================================================================
R = x.' * y;
asserts.istrue(relativeError(R, xd.' * yd) < tolerance);
%=============================================================================
z = complex(x(1:2e6), y(1:2e6));
w = complex(y(1:2e6), x(1:2e6));
R = z.' * w;
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, double(z).' * double(w)) < tolerance);
R = z' * w;
asserts.istrue(relativeError(R, double(z)' * double(w)) < tolerance);
%=============================================================================
A = reshape(x(1:4e6), 4, 1e6);
B = reshape(y(1:4e6), 1e6, 4);
R = A * B;
asserts.isequal(class(R), 'single');
asserts.isequal(size(R), [4 4]);
asserts.istrue(relativeError(R, double(A) * double(B)) < tolerance);
%=============================================================================
R = A * y(1:1e6);
asserts.isequal(size(R), [4 1]);
asserts.istrue(relativeError(R, double(A) * double(y(1:1e6))) < tolerance);
%=============================================================================
R = x(1:1e6)' * B;
asserts.isequal(size(R), [1 4]);
asserts.istrue(relativeError(R, double(x(1:1e6))' * double(B)) < tolerance);
%=============================================================================
% short and exact products are unchanged
asserts.isequal(single([1 2 3]) * single([4; 5; 6]), single(32));
asserts.isequal(single([1 2; 3 4]) * single([5 6; 7 8]), single([19 22; 43 50]));
asserts.isequal(single([1 2 3])' * single([4 5 6]), single([4 5 6; 8 10 12; 12 15 18]));
asserts.isequal(single([1 + 2i, 3]) * single([2; 1i]), single(2 + 7i));
%=============================================================================
