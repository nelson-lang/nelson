%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% minimum phase sequence 1 - a * z^(-1): xhat(n) = -a ^ n / n for n > 0
a = 0.5;
n = 64;
[xhat, nd] = cceps([1, -a], n);
asserts.isequal(size(xhat), [1 n]);
asserts.isequal(nd, 0);
asserts.isapprox(xhat(1), 0, 1e-12, 1e-12);
k = 1:10;
asserts.isapprox(xhat(k + 1), -a .^ k ./ k, 1e-12, 1e-12);
asserts.isapprox(xhat(n:-1:n - 9), zeros(1, 10), 1e-12, 1e-12);
%=============================================================================
% maximum phase sequence 1 - b * z, delayed by one sample
b = 0.4;
[xhat, nd] = cceps([-b, 1], n);
asserts.isequal(nd, -1);
asserts.isapprox(xhat(1), 0, 1e-12, 1e-12);
asserts.isapprox(xhat(n + 1 - k), -b .^ k ./ k, 1e-12, 1e-12);
asserts.isapprox(xhat(2:11), zeros(1, 10), 1e-12, 1e-12);
%=============================================================================
% cepstrum from the zeros of the Z-transform
x = [1 0.5 0.25 0.1];
[xhat, nd, xhat1] = cceps(x, 128);
asserts.isequal(nd, 0);
asserts.isequal(size(xhat1), size(xhat));
asserts.isapprox(xhat, xhat1, 1e-10, 1e-10);
x = [0 0 1 2.5 1];
[xhat, nd, xhat1] = cceps(x, 256);
asserts.isequal(nd, -3);
asserts.isapprox(xhat, xhat1, 1e-10, 1e-10);
% the circular delay nd depends on the transform length: with the default
% length (here 5) the same delayed sequence gives a positive nd
[~, nd] = cceps([0 0 1 2.5 1]);
asserts.isequal(nd, 2);
%=============================================================================
% the cepstrum of a convolution is the sum of the cepstra
x1 = [1 0.5 0.2];
x2 = [1 -0.3 0.1 0.05];
c1 = cceps(x1, 256);
c2 = cceps(x2, 256);
c12 = cceps(conv(x1, x2), 256);
asserts.isapprox(c12, c1 + c2, 1e-10, 1e-10);
%=============================================================================
% orientation and default length
xhat = cceps([3; 1; 0.5; 0.2]);
asserts.isequal(size(xhat), [4 1]);
asserts.istrue(isreal(xhat));
%=============================================================================
asserts.checkerror('cceps([1 2; 3 4])', _('Input signal must be a real vector.'));
asserts.checkerror('cceps(1i)', _('Input signal must be a real vector.'));
asserts.checkerror('cceps([1 2 3], 0)', _('Cepstrum length must be a positive integer scalar.'));
asserts.checkerror('cceps([1 -1])', _('The Fourier transform of the input signal has zero values: its complex cepstrum is not defined.'));
%=============================================================================
