%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 8-->
% <--ADV-CLI MODE-->
%=============================================================================
A = [-1.5, -2; 1, 0];
B = [0.5; 0];
C = [0, 1];
D = 0;
sys = ss(A, B, C, D);
w = [1 10 100];
[H, wout] = freqresp(sys, w)

asserts.isequal(size(H), [1 1 3]);
asserts.isapprox(H(1), 0.1538 - 0.2308i, 1e-3)
asserts.isapprox(H(2), -0.0050 - 0.0008i, 1e-1)
asserts.istrue(H(3) - eps < eps);
asserts.isequal(wout, w);
% Descriptor model: freqresp honours the E matrix.
sysE = ss(A, B, C, D);
sysE.E = [2 0; 0 1];
asserts.isapprox(freqresp(sysE, 1), C * ((1i * sysE.E - A) \ B) + D, 1e-10);
%=============================================================================
% Discrete state-space: the frequency point is s = exp(1i * w * Ts).
sysd = c2d(ss(A, B, C, D), 0.1);
wd = [0.1 0.7 2.5];
Hd = freqresp(sysd, wd);
asserts.isequal(size(Hd), [1 1 3]);
asserts.isapprox(Hd, freqresp(tf(sysd), wd), 1e-9);
asserts.isapprox(Hd(1), evalfr(sysd, exp(1i * wd(1) * sysd.Ts)), 1e-12);
%=============================================================================
% MIMO state-space: every channel matches the transfer-function path.
Am = [-2 0; 0 -3];
Bm = eye(2);
Cm = [1 1; 0 2];
Dm = zeros(2, 2);
smimo = ss(Am, Bm, Cm, Dm);
wm = [0.5 2 7];
Hm = freqresp(smimo, wm);
asserts.isequal(size(Hm), [2 2 3]);
asserts.isapprox(Hm, freqresp(tf(smimo), wm), 1e-9);
asserts.isapprox(Hm(1, 1, 1), 1 / (1i * 0.5 + 2), 1e-12);
asserts.isapprox(Hm(2, 2, 1), 2 / (1i * 0.5 + 3), 1e-12);
asserts.istrue(abs(Hm(2, 1, 1)) < 1e-12);
%=============================================================================
% freqresp and evalfr agree at the same complex frequency.
asserts.isapprox(squeeze(freqresp(sys, 1)), evalfr(sys, 1i), 1e-12);
%=============================================================================
G = tf(1, [1 1]);
h1 = freqresp(G, 3);
asserts.isapprox(h1, 0.1000 - 0.3000i, 1e-2);
%=============================================================================
num = [1 2];
den = [1 3 2];
sys = tf(num, den);
w = linspace(0, 100, 60);
[resp, freq] = freqresp(sys, w);

f = figure();
subplot(2, 1, 1);
plot(freq, 20 * log10(abs(squeeze(resp))));
ylabel('Amplitude (dB)');
subplot(2, 1, 2);
plot(freq, angle(squeeze(resp)) * 180 / pi);
ylabel('Phase (degrees)');
xlabel('Frequency (Hz)');
asserts.istrue(gca().Position(2) >= 0.1);
%=============================================================================
