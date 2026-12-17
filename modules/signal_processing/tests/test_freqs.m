%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% first order low-pass filter 1 / (s + 1)
h = freqs(1, [1 1], [0 1 10]);
asserts.isapprox(h, [1, 0.5 - 0.5i, (1 - 10i) / 101], 1e-15, 1e-15);
asserts.isapprox(abs(h(2)), 1 / sqrt(2), 1e-15, 1e-15);
%=============================================================================
% the response has the shape of the frequencies
b = [1 2];
a = [1 3 2];
w = [1; 2; 3];
h = freqs(b, a, w);
asserts.isequal(size(h), [3 1]);
asserts.isapprox(h, polyval(b, 1i * w) ./ polyval(a, 1i * w), 1e-15, 1e-15);
asserts.isapprox(h(1), 0.5 - 0.5i, 1e-15, 1e-15);
h = freqs(b, a, w.');
asserts.isequal(size(h), [1 3]);
asserts.isapprox(freqs(b.', a.', w), freqs(b, a, w), 1e-14, 1e-14);
%=============================================================================
% frequencies chosen by the function: 200 by default
[h, w] = freqs(b, a);
asserts.isequal(size(h), [200 1]);
asserts.isequal(size(w), [200 1]);
asserts.istrue(all(w > 0));
asserts.istrue(all(diff(w) > 0));
asserts.istrue(w(1) <= 0.1 && w(end) >= 20);
asserts.isapprox(h, polyval(b, 1i * w) ./ polyval(a, 1i * w), 1e-14, 1e-14);
[h, w] = freqs(b, a, 64);
asserts.isequal(size(h), [64 1]);
asserts.isequal(size(w), [64 1]);
h2 = freqs(b, a, 64);
asserts.isapprox(h2, h, 1e-14, 1e-14);
[h, w] = freqs(b, a, []);
asserts.isequal(size(h), [200 1]);
%=============================================================================
% resonant second order filter: the range covers the resonance
[h, w] = freqs(1, [1 0.02 100]);
[peak, index] = max(abs(h));
asserts.isapprox(w(index), 10, 1e-12, 1e-12);
asserts.isapprox(peak, 5, 1e-12, 1e-12);
asserts.isequal(size(w), [200 1]);
asserts.istrue(all(diff(w) > 0));
%=============================================================================
% pure gain
[h, w] = freqs(3, 2, 5);
asserts.isapprox(h, 1.5 * ones(5, 1), 1e-15, 1e-15);
%=============================================================================
asserts.checkerror('freqs(1, [])', _('Filter coefficients must be numeric vectors.'));
asserts.checkerror('freqs({1}, [1 2])', _('Filter coefficients must be numeric vectors.'));
asserts.checkerror('freqs(1, [1 2], ''a'')', _('Third argument must be a real vector of angular frequencies or a number of points.'));
%=============================================================================
