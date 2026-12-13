%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% low-pass filter, even order: symmetric impulse response of length n + 1
n = 20;
[b, err, res] = firpm(n, [0 0.4 0.5 1], [1 1 0 0]);
asserts.isequal(size(b), [1 n + 1]);
asserts.isapprox(b, b(end:-1:1), 1e-14, 1e-14);
asserts.istrue(isreal(b));
asserts.istrue(err > 0);
%=============================================================================
% optimality (alternation theorem): the weighted error reaches its maximum
% err, with alternating signs, at n / 2 + 2 frequencies of the grid
weightedError = res.wt .* res.error;
asserts.isapprox(max(abs(weightedError)), err, 1e-10, 1e-10);
extremal = weightedError(res.iextr);
asserts.isequal(numel(res.iextr), n / 2 + 2);
asserts.isapprox(abs(extremal), err * ones(size(extremal)), 1e-10, 1e-10);
asserts.istrue(all(sign(extremal(1:end - 1)) == -sign(extremal(2:end))));
asserts.isequal(res.fextr, res.fgrid(res.iextr));
%=============================================================================
% result structure
asserts.isequal(fieldnames(res), {'fgrid'; 'des'; 'wt'; 'H'; 'error'; 'iextr'; 'fextr'});
count = numel(res.fgrid);
asserts.isequal(size(res.fgrid), [count 1]);
asserts.isequal(size(res.des), [count 1]);
asserts.isequal(size(res.wt), [count 1]);
asserts.isequal(size(res.H), [count 1]);
asserts.isequal(size(res.error), [count 1]);
asserts.istrue(all(diff(res.fgrid) > 0));
asserts.istrue(all(res.fgrid <= 0.4 | res.fgrid >= 0.5));
asserts.isequal(res.fgrid([1 end]), [0; 1]);
% H is the frequency response of the filter on the grid
H = zeros(count, 1);
for k = 0:n
  H = H + b(k + 1) * exp(-1i * pi * res.fgrid * k);
end
asserts.isapprox(res.H, H, 1e-12, 1e-12);
asserts.isapprox(res.error, res.des - real(H .* exp(1i * pi * res.fgrid * n / 2)), 1e-12, 1e-12);
%=============================================================================
% the ripples are below err on a dense set of frequencies
[h, w] = freqz(b, 1, 4096);
f = w / pi;
asserts.istrue(max(abs(abs(h(f <= 0.4)) - 1)) <= err * (1 + 1e-2));
asserts.istrue(max(abs(h(f >= 0.5))) <= err * (1 + 1e-2));
%=============================================================================
% weights: the stopband ripple is ten times smaller than the passband ripple
[b, err, res] = firpm(n, [0 0.4 0.5 1], [1 1 0 0], [1 10]);
passband = res.fgrid <= 0.4;
asserts.isapprox(max(abs(res.error(passband))), err, 1e-10, 1e-10);
asserts.isapprox(max(abs(res.error(~passband))), err / 10, 1e-10, 1e-10);
asserts.isequal(res.wt(passband), ones(sum(passband), 1));
asserts.isequal(res.wt(~passband), 10 * ones(sum(~passband), 1));
%=============================================================================
% odd order: symmetric impulse response with a zero at the Nyquist frequency
b = firpm(17, [0 0.3 0.4 0.6 0.7 1], [0 0 1 1 0 0]);
asserts.isequal(size(b), [1 18]);
asserts.isapprox(b, b(end:-1:1), 1e-14, 1e-14);
asserts.isapprox(sum(b .* (-1) .^ (0:17)), 0, 1e-14, 1e-14);
%=============================================================================
% odd order with a nonzero gain at the Nyquist frequency: the order is increased
lastwarn('');
b = firpm(21, [0 0.5 0.6 1], [0 0 1 1]);
[message, identifier] = lastwarn();
asserts.isequal(identifier, 'Nelson:signal:firpm:orderIncreased');
asserts.isequal(size(b), [1 23]);
asserts.isapprox(b, firpm(22, [0 0.5 0.6 1], [0 0 1 1]), 1e-14, 1e-14);
%=============================================================================
% amplitudes are linearly interpolated inside the bands
[b, err, res] = firpm(30, [0 0.5 0.6 1], [1 0.5 0 0]);
asserts.isapprox(res.des(res.fgrid <= 0.5), 1 - res.fgrid(res.fgrid <= 0.5), 1e-14, 1e-14);
asserts.istrue(err < 0.05);
%=============================================================================
% Hilbert transformers: antisymmetric impulse response, unit gain in the band
[b, err, res] = firpm(20, [0.1 0.9], [1 1], 'hilbert');
asserts.isequal(size(b), [1 21]);
asserts.isapprox(b, -b(end:-1:1), 1e-14, 1e-14);
asserts.isapprox(b(1:2:end), zeros(1, 11), 1e-12, 1e-12);
h = freqz(b, 1, pi * [0.1 0.3 0.5 0.7 0.9]);
asserts.istrue(max(abs(abs(h) - 1)) <= err * (1 + 1e-3));
asserts.isapprox(res.H, 1i * (res.des - res.error) .* exp(-1i * pi * res.fgrid * 10), 1e-12, 1e-12);
[b, err] = firpm(21, [0.1 1], [1 1], 'h');
asserts.isequal(size(b), [1 22]);
asserts.isapprox(b, -b(end:-1:1), 1e-14, 1e-14);
asserts.istrue(err < 0.05);
asserts.isequal(firpm(20, [0.1 0.9], [1 1], 'HILBERT'), firpm(20, [0.1 0.9], [1 1], 'hilbert'));
%=============================================================================
% differentiators: gain proportional to the frequency, relative error
[b, err, res] = firpm(21, [0 1], [0 pi], 'differentiator');
asserts.isequal(size(b), [1 22]);
asserts.isapprox(b, -b(end:-1:1), 1e-14, 1e-14);
asserts.isapprox(b(11), 4 / pi, 1e-2, 1e-2);
h = freqz(b, 1, pi * [0.2; 0.5; 0.8]);
asserts.isapprox(abs(h(:)), pi * [0.2; 0.5; 0.8], 2e-2, 2e-2);
% the relative error is err / (2 * pi) at every frequency
asserts.istrue(max(abs(abs(h(:)) ./ (pi * [0.2; 0.5; 0.8]) - 1)) <= err / (2 * pi) * (1 + 1e-2));
asserts.isapprox(res.wt, 2 ./ res.fgrid, 1e-12, 1e-12);
asserts.isapprox(max(abs(res.wt .* res.error)), err, 1e-10, 1e-10);
[b, err] = firpm(30, [0 0.5 0.6 1], [0 0.5 * pi 0 0], 'd');
asserts.isequal(size(b), [1 31]);
asserts.isapprox(b, -b(end:-1:1), 1e-14, 1e-14);
asserts.isapprox(b(16), 0, 1e-14, 1e-14);
%=============================================================================
% grid density
[b16, err16] = firpm(30, [0 0.4 0.5 1], [1 1 0 0]);
[b32, err32, res32] = firpm(30, [0 0.4 0.5 1], [1 1 0 0], {32});
[b16bis, err16bis, res16] = firpm(30, [0 0.4 0.5 1], [1 1 0 0], {16});
asserts.isequal(b16bis, b16);
asserts.istrue(numel(res32.fgrid) > 1.9 * numel(res16.fgrid));
asserts.isapprox(b32, b16, 1e-3, 1e-3);
asserts.istrue(err32 >= err16 * (1 - 1e-9));
[b, err] = firpm(30, [0 0.4 0.5 1], [1 1 0 0], [1 10], {32});
asserts.isequal(b, firpm(30, [0 0.4 0.5 1], [1 1 0 0], {32}, [1 10]));
lastwarn('');
b = firpm(30, [0 0.4 0.5 1], [1 1 0 0], {8});
[message, identifier] = lastwarn();
asserts.isequal(identifier, 'Nelson:signal:firpm:lowGridDensity');
%=============================================================================
% response given by a function
fresp = @(n, f, gf, w) deal(double(gf <= 0.45), w(1) * (gf <= 0.45) + w(2) * (gf > 0.45));
[b, err] = firpm(24, [0 0.4 0.5 1], fresp, [1 10]);
[bref, errref] = firpm(24, [0 0.4 0.5 1], [1 1 0 0], [1 10]);
asserts.isapprox(b, bref, 1e-13, 1e-13);
asserts.isapprox(err, errref, 1e-13, 1e-13);
% additional parameters in a cell array
frespGain = @(n, f, gf, w, gain) deal(gain * double(gf <= 0.45), ones(size(gf)));
b = firpm(24, [0 0.4 0.5 1], {frespGain, 3});
asserts.isapprox(b, 3 * firpm(24, [0 0.4 0.5 1], [1 1 0 0]), 1e-12, 1e-12);
% antisymmetric filter with a response function
frespOne = @(n, f, gf, w) deal(ones(size(gf)), ones(size(gf)));
b = firpm(20, [0.1 0.9], frespOne, 1, 'hilbert');
asserts.isapprox(b, firpm(20, [0.1 0.9], [1 1], 'hilbert'), 1e-13, 1e-13);
%=============================================================================
% high order
[b, err, res] = firpm(400, [0 0.2 0.21 1], [1 1 0 0], [1 100]);
asserts.isequal(size(b), [1 401]);
asserts.isapprox(max(abs(res.wt .* res.error)), err, 1e-8, 1e-8);
asserts.isapprox(sum(b), 1, 2 * err);
%=============================================================================
asserts.checkerror('firpm(2, [0 1], [1 1])', _('Filter order must be an integer of 3 or more.'));
asserts.checkerror('firpm(10.5, [0 1], [1 1])', _('Filter order must be an integer of 3 or more.'));
asserts.checkerror('firpm(10, [0 0.4 0.5], [1 1 0])', _('Band edges must be a real vector with an even number of elements.'));
asserts.checkerror('firpm(10, [0 0.4 0.5 1.2], [1 1 0 0])', _('Band edges must be between 0 and 1.'));
asserts.checkerror('firpm(10, [0 0.5 0.4 1], [1 1 0 0])', _('Band edges must be nondecreasing.'));
asserts.checkerror('firpm(10, [0 0.5 0.5 1], [1 1 0 0])', _('Adjacent bands are not allowed.'));
asserts.checkerror('firpm(10, [0 0.4 0.5 1], [1 1 0])', _('Band edges and amplitudes must have the same length.'));
asserts.checkerror('firpm(10, [0 0.4 0.5 1], ''a'')', _('Amplitudes must be a real vector or a function handle.'));
asserts.checkerror('firpm(10, [0 0.4 0.5 1], [1 1 0 0], [1 2 3])', _('Weights must be a real vector with one element per band.'));
asserts.checkerror('firpm(10, [0 0.4 0.5 1], [1 1 0 0], [1 -1])', _('Weights must be positive.'));
asserts.checkerror('firpm(10, [0 0.4 0.5 1], [1 1 0 0], ''x'')', _('Filter type must be ''hilbert'' or ''differentiator''.'));
asserts.checkerror('firpm(10, [0 0.4 0.5 1], [1 1 0 0], {0})', _('Grid density must be a positive integer in a cell array.'));
%=============================================================================
