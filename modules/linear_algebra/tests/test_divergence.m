%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
[x, y] = meshgrid(1:4, 1:3);
u = x .^ 2 .* y;
v = sin(x) + y .^ 3;
expected = [10 11 13 14; 19 21 25 27; 28 31 37 40];
asserts.isapprox(divergence(x, y, u, v), expected, 1e-12);
asserts.isapprox(divergence(u, v), expected, 1e-12);
% a grid with uneven steps
[x, y] = meshgrid([0 1 3 6], [0 2 3]);
asserts.isapprox(divergence(x, y, x .^ 2, y .^ 2), [3 5 9 11; 4 6 10 12; 6 8 12 14], 1e-12);
%=============================================================================
[x, y, z] = meshgrid(1:3, 1:4, 1:2);
u = x .* y;
v = y .^ 2 + z;
w = x .* z .^ 2;
d = divergence(x, y, z, u, v, w);
expected = [7 9 12 14 10 12 15 17 13 15 18 20 7 9 12 14 10 12 15 17 13 15 18 20];
asserts.isequal(size(d), [4 3 2]);
asserts.isapprox(d(:)', expected, 1e-12);
asserts.isapprox(divergence(u, v, w), d, 1e-12);
%=============================================================================
msg = 'X, Y, U and V must have the same size.';
assert_checkerror('divergence(1:3, 1:4)', msg, 'Nelson:divergence:inputSizeMismatch');
assert_checkerror('divergence(1, 2, 3)', 'U, V and W must be 3-D arrays.', 'Nelson:divergence:notVolume');
msg = 'Wrong number of input arguments.';
assert_checkerror('divergence(1, 2, 3, 4, 5)', msg, 'Nelson:divergence:invalidNumberOfInputs');
%=============================================================================
