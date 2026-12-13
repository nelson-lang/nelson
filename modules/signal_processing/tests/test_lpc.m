%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% second order autoregressive process
rng(1);
x = filter(1, [1 -0.9 0.5], randn(8192, 1));
[a, g] = lpc(x, 2);
asserts.isequal(size(a), [1 3]);
asserts.isapprox(a, [1 -0.9 0.5], 5e-2, 5e-2);
asserts.isapprox(g, 1, 1e-1, 1e-1);
asserts.istrue(isreal(a));
%=============================================================================
% the coefficients solve the autocorrelation normal equations
x = [2 1 -1 3 0.5 -2 1 4].';
m = numel(x);
r = zeros(4, 1);
for lag = 0:3
  r(lag + 1) = sum(x(1 + lag:m) .* x(1:m - lag)) / m;
end
[a, g] = lpc(x, 3);
R = toeplitz(r(1:3));
REF = [1, (-R \ r(2:4)).'];
asserts.isapprox(a, REF, 1e-12, 1e-12);
asserts.isapprox(g, r.' * a.', 1e-12, 1e-12);
%=============================================================================
% default order and orientation
a = lpc(x);
asserts.isequal(size(a), [1 m]);
asserts.isapprox(lpc(x.', 3), lpc(x, 3), 1e-14, 1e-14);
asserts.isapprox(lpc(x, []), lpc(x), 1e-14, 1e-14);
%=============================================================================
% matrix: one signal per column
[a, g] = lpc([x, 2 * x(end:-1:1)], 3);
asserts.isequal(size(a), [2 4]);
asserts.isequal(size(g), [2 1]);
[a1, g1] = lpc(x, 3);
[a2, g2] = lpc(2 * x(end:-1:1), 3);
asserts.isapprox(a, [a1; a2], 1e-13, 1e-13);
asserts.isapprox(g, [g1; g2], 1e-13, 1e-13);
%=============================================================================
% the prediction filter is minimum phase
asserts.istrue(all(abs(roots(a1)) < 1));
%=============================================================================
% complex signal
xc = x + 1i * x(end:-1:1);
[a, g] = lpc(xc, 2);
asserts.istrue(~isreal(a));
asserts.istrue(isreal(g));
asserts.istrue(g > 0);
%=============================================================================
% order equal to the length of the signal
a = lpc([1 2 3], 3);
asserts.isequal(size(a), [1 4]);
%=============================================================================
asserts.checkerror('lpc([])', _('Input signal must be a nonempty numeric vector or matrix.'));
asserts.checkerror('lpc(1:5, 9)', _('Prediction order must be less than or equal to the length of the input signal.'));
asserts.checkerror('lpc(1:5, 1.5)', _('Prediction order must be a nonnegative integer scalar.'));
%=============================================================================
