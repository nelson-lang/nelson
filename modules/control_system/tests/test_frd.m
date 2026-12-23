%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% response data
f = frd([1 2+1i 3], [1 2 3]);
asserts.istrue(islti(f));
asserts.isequal(size(f), [1 1]);
asserts.isequal(squeeze(f.ResponseData), [1; 2+1i; 3]);
asserts.isequal(f.Frequency, [1; 2; 3]);
asserts.isequal(f.FrequencyUnit, 'rad/TimeUnit');
f.freq = [6 5 4];
asserts.isequal(squeeze(f.ResponseData), [3; 2+1i; 1]);
asserts.checkerror("frd([1 2], [1 2 3])", sprintf(_('One response is expected for each frequency: %d responses for %d frequencies.'), 2, 3));
asserts.checkerror("frd([1 2 3], [1 1 2])", _('Each frequency can only be given once.'));
msg = '';
try
  frd(tf(1, [1 1]));
catch ME
  msg = ME.message;
end
asserts.isfalse(isempty(msg));
%=============================================================================
% response of a model, the delays are kept apart
sys = tf(1, [1 1], 'InputDelay', 0.5);
g = frd(sys, [1 2 3]);
asserts.isequal(g.InputDelay, 0.5);
asserts.isapprox(squeeze(g.ResponseData), 1 ./ (1 + 1i * [1; 2; 3]), 1e-14);
asserts.isapprox(freqresp(g, [1 2 3]), freqresp(sys, [1 2 3]), 1e-14);
asserts.isequal(absorbDelay(g).InputDelay, 0);
%=============================================================================
% operations
a = tf(1, [1 1]);
b = tf([1 2], [1 3 5]);
w = [0.5 1 4];
A = frd(a, w);
for op = {@plus, @minus, @mtimes, @mrdivide, @mldivide, @feedback, @horzcat, @vertcat, @append}
  R = op{1}(A, b);
  asserts.istrue(isa(R, 'frd'));
  asserts.isapprox(R.ResponseData, freqresp(op{1}(a, b), w), 1e-12);
end
asserts.isapprox(inv(A).ResponseData, 1 ./ A.ResponseData, 1e-14);
asserts.checkerror("frd(1:2, [1 2]) + frd(1:2, [1 3])", _('The models must have the same frequencies.'));
%=============================================================================
% frequencies
h = frd([1 2 3], [1 2 3], 'FrequencyUnit', 'Hz');
asserts.isapprox(chgFreqUnit(h, 'rad/s').Frequency, 2 * pi * [1; 2; 3], 1e-12);
asserts.isequal(fselect(h, 2, 3).Frequency, [2; 3]);
asserts.isequal(fselect(h, 1).Frequency, 1);
asserts.isequal(fdel(h, 2.1).Frequency, [1; 3]);
asserts.isequal(fcat(fselect(h, 3), fselect(h, 1:2)).Frequency, [1; 2; 3]);
asserts.checkerror("fcat(frd(1, 1), frd(1, 1))", _('Each frequency can only be given once.'));
r = interp(h, [0.5 2]);
asserts.isequal(squeeze(r.ResponseData), [NaN; 2]);
% the magnitude is a power of the frequency
asserts.isapprox(interp(frd([1 4], [1 2]), 1.5).ResponseData, 2.25, 1e-14);
[H, w, Ts] = frdata(h, 'v');
asserts.isequal(H, [1; 2; 3]);
asserts.isequal(w, [1; 2; 3]);
asserts.isequal(Ts, 0);
asserts.isapprox(fnorm(frd(diag([3 4]), 1)).ResponseData, 4, 1e-14);
%=============================================================================
% channels, arrays and unsupported functions
m = frd(reshape(1:12, 2, 2, 3), [1 2 3]);
asserts.isequal(squeeze(m(2, 1).ResponseData), [2; 6; 10]);
m(1, 1) = tf(5);
asserts.isequal(squeeze(m(1, 1).ResponseData), [5; 5; 5]);
s = stack(1, h, h);
asserts.isequal(size(s), [1 1 2 1]);
asserts.checkerror("pole(frd(1, 1))", sprintf(_('The function %s does not support models made of frequency response data.'), 'pole'));
%=============================================================================
txt = evalc('h');
asserts.istrue(contains(txt, 'Frequency(Hz)'));
asserts.istrue(contains(txt, _('Continuous-time frequency response.')));
%=============================================================================
