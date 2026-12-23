%=============================================================================

% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================

% This file is part of Nelson.
%=============================================================================

% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================

% delays of a model
sys = tf(1, [1 1], 'InputDelay', 1, 'OutputDelay', 2);
asserts.istrue(hasdelay(sys));
asserts.isfalse(hasInternalDelay(sys));
asserts.isequal(totaldelay(sys), 3);
asserts.isfalse(hasdelay(tf(1, [1 1])));
%=============================================================================
% discrete-time delays become poles at zero
sys = tf(1, [1 0.5], 0.1, 'InputDelay', 2);
R = absorbDelay(sys);
asserts.isfalse(hasdelay(R));
asserts.isequal(R.Denominator{1}, [1 0.5 0 0]);
%=============================================================================
% rational approximation of a delay
[num, den] = pade(1, 1);
asserts.isapprox(num / den(1), [-1 2], 1e-12);
asserts.isapprox(den / den(1), [1 2], 1e-12);
R = pade(tf(1, [1 1], 'InputDelay', 1), 2);
asserts.isfalse(hasdelay(R));
asserts.isapprox(evalfr(R, 0.1i), exp(-0.1i) / (1 + 0.1i), 1e-6);
%=============================================================================
% internal delays
sys = feedback(ss(-1, 1, 1, 0, 'InputDelay', 0.5), 1);
asserts.istrue(hasInternalDelay(sys));
[H, tau] = getDelayModel(sys);
asserts.isequal(tau, 0.5);
asserts.isequal(size(H), [2 2]);
R = setDelayModel(H, tau);
asserts.isapprox(evalfr(R, 1i), evalfr(sys, 1i), 1e-12);
%=============================================================================
% the simulation is compared with the exact response of the loop
t = 0:0.1:2.9;
y = lsim(feedback(ss(tf(1, [1 1], 'InputDelay', 1)), 1), ones(size(t)), t);
first = (1 - exp(-(t - 1))) .* (t >= 1);
second = (1 - exp(-(t - 2)) - (t - 2) .* exp(-(t - 2))) .* (t >= 2);
asserts.isapprox(y.', first - second, 1e-4);
%=============================================================================

