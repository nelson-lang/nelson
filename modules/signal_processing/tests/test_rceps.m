%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% definition
x = [3 1 0.5 0.2 0.1 0.05 0.01];
y = rceps(x);
asserts.isequal(size(y), size(x));
asserts.isapprox(y, real(ifft(log(abs(fft(x))))), 1e-14, 1e-14);
asserts.isapprox(y(1), mean(log(abs(fft(x)))), 1e-14, 1e-14);
%=============================================================================
% the real cepstrum is even, and it is the even part of the complex cepstrum
n = numel(x);
asserts.isapprox(y(2:n), y(n:-1:2), 1e-14, 1e-14);
c = cceps(x);
asserts.isapprox(y(2:n), (c(2:n) + c(n:-1:2)) / 2, 1e-12, 1e-12);
%=============================================================================
% minimum phase reconstruction: same magnitude spectrum, zeros inside the unit circle
x = [0 0 1 -2.5 1 0 0 0];
[y, ym] = rceps(x);
asserts.isequal(size(ym), size(x));
asserts.isapprox(abs(fft(ym)), abs(fft(x)), 1e-12, 1e-12);
[~, ymOfYm] = rceps(ym);
asserts.isapprox(ymOfYm, ym, 1e-12, 1e-12);
%=============================================================================
% a minimum phase sequence is its own reconstruction, when aliasing is negligible
x = [1, -0.5, zeros(1, 62)];
[y, ym] = rceps(x);
asserts.isapprox(ym, x, 1e-9, 1e-9);
%=============================================================================
% the real cepstrum does not depend on the phase
x = [1 0.5 0.25 0.1 0 0 0 0];
asserts.isapprox(rceps(x), rceps(x(end:-1:1)), 1e-13, 1e-13);
%=============================================================================
% orientation, even and odd lengths
[y, ym] = rceps([3; 1; 0.5; 0.2]);
asserts.isequal(size(y), [4 1]);
asserts.isequal(size(ym), [4 1]);
[y, ym] = rceps(5);
asserts.isapprox(y, log(5), 1e-15, 1e-15);
asserts.isapprox(ym, 5, 1e-14, 1e-14);
%=============================================================================
asserts.checkerror('rceps(''a'')', _('Input signal must be a real vector.'));
asserts.checkerror('rceps([1 2; 3 4])', _('Input signal must be a real vector.'));
asserts.checkerror('rceps([1 -1])', _('The Fourier transform of the input signal has zero values: its real cepstrum is not defined.'));
%=============================================================================
