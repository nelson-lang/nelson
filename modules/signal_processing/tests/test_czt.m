%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% with the default contour, the chirp Z-transform is the discrete Fourier transform
rng(2);
x = randn(1, 37) + 1i * randn(1, 37);
y = czt(x);
asserts.isequal(size(y), [1 37]);
asserts.isapprox(y, fft(x), 1e-10, 1e-10);
asserts.isapprox(czt(x.'), fft(x.'), 1e-10, 1e-10);
asserts.isapprox(czt(x, 64), fft(x, 64), 1e-10, 1e-10);
%=============================================================================
% definition: Z-transform on the spiral z = a * w ^ (-k)
m = 50;
w = exp(-2i * pi * 0.01);
a = 1.1 * exp(0.3i);
y = czt(x.', m, w, a);
zk = a * w .^ (-(0:m - 1).');
REF = zeros(m, 1);
for k = 1:m
  REF(k) = sum(x(:) .* zk(k) .^ (-(0:36).'));
end
asserts.isequal(size(y), [m 1]);
asserts.isapprox(y, REF, 1e-9, 1e-9);
%=============================================================================
% zoom on a narrow band: samples of the Fourier transform between two frequencies
n = 128;
fs = 1000;
t = (0:n - 1) / fs;
s = cos(2 * pi * 203.4 * t);
f1 = 190;
f2 = 220;
m = 301;
w = exp(-2i * pi * (f2 - f1) / ((m - 1) * fs));
a = exp(2i * pi * f1 / fs);
y = czt(s, m, w, a);
f = f1 + (0:m - 1) * (f2 - f1) / (m - 1);
[~, index] = max(abs(y));
asserts.isapprox(f(index), 203.4, 1e-3, 1e-3);
%=============================================================================
% matrix: columns are transformed, empty arguments give the defaults
X = [x.', 2 * x.'];
Y = czt(X, 16);
asserts.isequal(size(Y), [16 2]);
asserts.isapprox(Y(:, 2), 2 * Y(:, 1), 1e-12, 1e-12);
asserts.isapprox(czt(x, [], [], 1), fft(x), 1e-10, 1e-10);
%=============================================================================
% real contour
y = czt([1 2 3], 3, 0.5, 2);
z = 2 * 0.5 .^ (-(0:2));
REF = 1 + 2 ./ z + 3 ./ z .^ 2;
asserts.isapprox(y, REF, 1e-12, 1e-12);
%=============================================================================
asserts.checkerror('czt([])', _('Input signal must be a nonempty numeric vector or matrix.'));
asserts.checkerror('czt(1:4, 0)', _('Transform length must be a positive integer scalar.'));
asserts.checkerror('czt(1:4, 4, [1 2])', _('Ratio between contour points must be a numeric scalar.'));
asserts.checkerror('czt(1:4, 4, 1, [1 2])', _('Contour starting point must be a numeric scalar.'));
%=============================================================================
