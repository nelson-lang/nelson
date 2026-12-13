%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
num = [-4 48 -18 250 600];
den = [1 30 282 525 60];
H = tf(num, den);
[mag, phase, wout] = nichols(H);
nw = numel(wout);
asserts.isequal(size(wout), [nw 1]);
asserts.isequal(size(mag), [1 1 nw]);
asserts.isequal(size(phase), [1 1 nw]);
asserts.istrue(nw >= 100);
asserts.istrue(all(diff(wout) > 0));
asserts.istrue(all(mag(:) > 0));
%=============================================================================
% magnitude in absolute units, phase in degrees
w = [0.1 1 10];
[mag, phase, wout] = nichols(H, w);
r = polyval(num, 1i * w) ./ polyval(den, 1i * w);
asserts.isequal(wout, w(:));
asserts.isequal(size(mag), [1 1 3]);
asserts.istrue(norm(reshape(mag, 1, []) - abs(r)) < 1e-12);
asserts.istrue(norm(reshape(phase, 1, []) - angle(r) * 180 / pi) < 1e-9);
%=============================================================================
% frequency range
[mag, phase, wout] = nichols(H, {1, 100});
asserts.istrue(abs(wout(1) - 1) < 1e-12);
asserts.istrue(abs(wout(end) - 100) < 1e-9);
asserts.isequal(size(mag, 3), numel(wout));
%=============================================================================
% the phase is unwrapped along the frequency
G = tf(1, [1 3 3 1]);
[mag, phase] = nichols(G, logspace(-2, 3, 200));
phase = phase(:);
asserts.istrue(abs(phase(1)) < 2);
asserts.istrue(abs(phase(end) + 270) < 1);
asserts.istrue(all(diff(phase) < 0));
%=============================================================================
% first order low pass filter at its corner frequency
[mag, phase] = nichols(tf(1, [1 1]), 1);
asserts.istrue(abs(mag - 1 / sqrt(2)) < 1e-12);
asserts.istrue(abs(phase + 45) < 1e-10);
%=============================================================================
% state-space model with two inputs and two outputs
sys = ss([-1 0; 0 -2], [1 0; 1 1], [1 0; 0 1], zeros(2));
[mag, phase, wout] = nichols(sys);
asserts.isequal(size(mag), [2 2 numel(wout)]);
asserts.isequal(size(phase), [2 2 numel(wout)]);
[mag, phase] = nichols(sys, 1);
asserts.istrue(abs(mag(1, 1) - 1 / sqrt(2)) < 1e-12);
asserts.istrue(abs(mag(2, 2) - 1 / sqrt(5)) < 1e-12);
asserts.isequal(mag(1, 2), 0);
asserts.istrue(abs(phase(1, 1) + 45) < 1e-10);
%=============================================================================
% zero-pole-gain model
[mag, phase] = nichols(zpk([], [-1 -2], 4), 2);
r = 4 / ((2i + 1) * (2i + 2));
asserts.istrue(abs(mag - abs(r)) < 1e-12);
asserts.istrue(abs(phase - angle(r) * 180 / pi) < 1e-9);
%=============================================================================
% discrete-time model: the frequencies stop at the Nyquist frequency
Hd = tf([1 0.5], [1 -0.5], 0.1);
[mag, phase, wout] = nichols(Hd);
asserts.istrue(abs(wout(end) - pi / 0.1) < 1e-9);
[mag, phase] = nichols(Hd, 2);
z = exp(2i * 0.1);
r = (z + 0.5) / (z - 0.5);
asserts.istrue(abs(mag - abs(r)) < 1e-12);
asserts.istrue(abs(phase - angle(r) * 180 / pi) < 1e-9);
%=============================================================================
% delays add a phase lag proportional to the frequency
g = tf(1, [1 1]);
g.InputDelay = 0.5;
w = [1 2];
[mag, phase] = nichols(g, w);
r = 1 ./ (1i * w + 1);
asserts.istrue(norm(reshape(mag, 1, []) - abs(r)) < 1e-12);
asserts.istrue(norm(reshape(phase, 1, []) - (angle(r) - 0.5 * w) * 180 / pi) < 1e-9);
%=============================================================================
asserts.checkerror('nichols(1)', sprintf(_('%s expected.'), 'LTI model'));
msg = _('Only one model is allowed when output arguments are requested.');
asserts.checkerror('[m, p] = nichols(tf(1, [1 1]), tf(1, [1 2]))', msg);
msg = sprintf(_('%s frequency interval must be specified as {wmin, wmax} real.'), '');
asserts.checkerror('[m, p] = nichols(tf(1, [1 1]), {10, 1})', msg);
asserts.checkerror('[m, p] = nichols(tf(1, [1 1]), [-1 1])', msg);
%=============================================================================
