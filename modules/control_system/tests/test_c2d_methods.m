%=============================================================================

% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================

% This file is part of Nelson.
%=============================================================================

% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================

% impulse: same impulse response at the sample times
Ts = 0.1;
sysd = c2d(tf(1, [1 1]), Ts, 'impulse');
asserts.isapprox(pole(sysd), exp(-Ts), 1e-12);
asserts.isapprox(evalfr(sysd, 2), Ts * 2 / (2 - exp(-Ts)), 1e-12);
%=============================================================================
% foh: exact for an input that is linear between two samples
sysd = c2d(tf(1, [1 0]), Ts, 'foh');
asserts.isapprox(evalfr(sysd, 2), Ts / 2 * 3, 1e-12);
%=============================================================================
% matched: poles and zeros are mapped by exp(s * Ts) and the gain is kept
sysd = c2d(zpk(-2, [-1 -3], 5), Ts, 'matched');
asserts.isapprox(sort(sysd.P{1}), sort(exp([-1; -3] * Ts)), 1e-12);
asserts.isapprox(sysd.Z{1}, exp(-2 * Ts), 1e-12);
asserts.isapprox(dcgain(sysd), 10 / 3, 1e-12);
%=============================================================================
% d2c is the inverse conversion
sys = tf([1 3], [1 3 2]);
for method = {'zoh', 'foh', 'tustin', 'matched'}
  R = d2c(c2d(sys, Ts, method{1}), method{1});
  asserts.isapprox(evalfr(R, 1i), evalfr(sys, 1i), 1e-8);
end
%=============================================================================

