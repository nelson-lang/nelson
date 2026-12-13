%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% third order approximation of exp(-0.1 * s)
[num, den] = pade(0.1, 3);
asserts.isequal(size(num), [1 4]);
asserts.isequal(size(den), [1 4]);
asserts.istrue(norm(num - [-1 120 -6000 120000]) < 1e-9);
asserts.istrue(norm(den - [1 120 6000 120000]) < 1e-9);
%=============================================================================
[num, den] = pade(2, 1);
asserts.istrue(norm(num - [-1 1]) < 1e-12);
asserts.istrue(norm(den - [1 1]) < 1e-12);
%=============================================================================
[num, den] = pade(1, 2);
asserts.istrue(norm(num - [1 -6 12]) < 1e-12);
asserts.istrue(norm(den - [1 6 12]) < 1e-12);
%=============================================================================
[num, den] = pade(2, 4);
asserts.istrue(norm(num - [1 -10 45 -105 105]) < 1e-10);
asserts.istrue(norm(den - [1 10 45 105 105]) < 1e-10);
%=============================================================================
num = pade(0.1, 2);
asserts.istrue(norm(num - [1 -60 1200]) < 1e-9);
%=============================================================================
% the approximation has unit gain at all frequencies and the phase of the
% delay at low frequencies
T = 0.5;
[num, den] = pade(T, 5);
w = logspace(-2, 3, 60);
r = polyval(num, 1i * w) ./ polyval(den, 1i * w);
asserts.istrue(max(abs(abs(r) - 1)) < 1e-9);
wLow = [0.01 0.1 1];
rLow = polyval(num, 1i * wLow) ./ polyval(den, 1i * wLow);
asserts.istrue(max(abs(angle(rLow) + wLow * T)) < 1e-8);
%=============================================================================
% no delay or order 0: unit gain
[num, den] = pade(0, 3);
asserts.isequal(num, 1);
asserts.isequal(den, 1);
[num, den] = pade(2, 0);
asserts.isequal(num, 1);
asserts.isequal(den, 1);
%=============================================================================
% transfer function with an input delay
g = tf(1, [1 1]);
g.InputDelay = 0.5;
gx = pade(g, 2);
asserts.istrue(isa(gx, 'tf'));
asserts.isequal(gx.InputDelay, 0);
[numRef, denRef] = pade(0.5, 2);
numerator = gx.Numerator{1};
denominator = gx.Denominator{1};
asserts.istrue(norm(numerator(end - 2:end) - numRef) < 1e-9);
asserts.istrue(norm(denominator - conv([1 1], denRef)) < 1e-9);
%=============================================================================
% Inf keeps the delay
gi = pade(g, Inf, 1, 1);
asserts.isequal(gi.InputDelay, 0.5);
asserts.isequal(gi.Denominator{1}, g.Denominator{1});
%=============================================================================
% input, output and transport delays with their own orders
g = tf(2, [1 3]);
g.InputDelay = 0.1;
g.OutputDelay = 0.2;
g.IODelay = 0.3;
gx = pade(g, 1, 2, 3);
asserts.isequal(gx.InputDelay, 0);
asserts.isequal(gx.OutputDelay, 0);
asserts.isequal(gx.IODelay, 0);
[n1, d1] = pade(0.1, 1);
[n2, d2] = pade(0.2, 2);
[n3, d3] = pade(0.3, 3);
s = 0.7i;
expected = 2 / (s + 3) * polyval(n1, s) / polyval(d1, s) * polyval(n2, s) / polyval(d2, s) * polyval(n3, s) / polyval(d3, s);
computed = polyval(gx.Numerator{1}, s) / polyval(gx.Denominator{1}, s);
asserts.istrue(abs(computed - expected) < 1e-10);
asserts.isequal(length(gx.Denominator{1}), 8);
%=============================================================================
% model without delay
g0 = tf(1, [1 1]);
gx0 = pade(g0, 3);
asserts.isequal(gx0.Numerator{1}, g0.Numerator{1});
asserts.isequal(gx0.Denominator{1}, g0.Denominator{1});
%=============================================================================
% state-space model with an output delay
gs = ss(-1, 1, 1, 0);
gs.OutputDelay = 0.2;
gsx = pade(gs, 2);
asserts.istrue(isa(gsx, 'ss'));
asserts.isequal(size(gsx.A), [3 3]);
asserts.isequal(gsx.OutputDelay, 0);
[n2, d2] = pade(0.2, 2);
s = 1.3i;
expected = 1 / (s + 1) * polyval(n2, s) / polyval(d2, s);
computed = gsx.C * ((s * eye(3) - gsx.A) \ gsx.B) + gsx.D;
asserts.istrue(abs(computed - expected) < 1e-10);
%=============================================================================
% state-space model with input delays on two inputs
gs = ss([-1 0; 0 -2], eye(2), [1 1], [0 0]);
gs.InputDelay = [0.1; 0.3];
gsx = pade(gs, [1; 2], [], []);
asserts.isequal(size(gsx.A), [5 5]);
[n1, d1] = pade(0.1, 1);
[n2, d2] = pade(0.3, 2);
s = 0.4i;
expected = [1 / (s + 1) * polyval(n1, s) / polyval(d1, s), 1 / (s + 2) * polyval(n2, s) / polyval(d2, s)];
computed = gsx.C * ((s * eye(5) - gsx.A) \ gsx.B) + gsx.D;
asserts.istrue(norm(computed - expected) < 1e-10);
%=============================================================================
% transfer function with two inputs and two outputs
g = tf({1, [1 2]; 3, [1 0]}, {[1 1], [1 3]; [1 4], [1 5 6]});
g.InputDelay = [0.1; 0.2];
g.OutputDelay = [0; 0.3];
gx = pade(g, 1, 2, 0);
asserts.isequal(size(gx), [2 2]);
asserts.isequal(gx.InputDelay, 0);
asserts.isequal(gx.OutputDelay, 0);
[n1, d1] = pade(0.2, 1);
[n2, d2] = pade(0.3, 2);
s = 0.9i;
expected = s / (s ^ 2 + 5 * s + 6) * polyval(n1, s) / polyval(d1, s) * polyval(n2, s) / polyval(d2, s);
computed = polyval(gx.Numerator{2, 2}, s) / polyval(gx.Denominator{2, 2}, s);
asserts.istrue(abs(computed - expected) < 1e-10);
[n1, d1] = pade(0.1, 1);
expected = 1 / (s + 1) * polyval(n1, s) / polyval(d1, s);
computed = polyval(gx.Numerator{1, 1}, s) / polyval(gx.Denominator{1, 1}, s);
asserts.istrue(abs(computed - expected) < 1e-10);
% delays kept with Inf
gk = pade(g, [1 Inf], [Inf 2], []);
asserts.isequal(gk.InputDelay(:), [0; 0.2]);
asserts.isequal(gk.OutputDelay, 0);
%=============================================================================
% zero-pole-gain model
gz = zpk(-2, [-1 -3], 4);
gz.IODelay = 0.3;
gzx = pade(gz, 1);
asserts.istrue(isa(gzx, 'zpk'));
asserts.isequal(gzx.IODelay, 0);
asserts.istrue(norm(sort(gzx.Z{1}(:)) - [-2; 2 / 0.3]) < 1e-9);
asserts.istrue(norm(sort(gzx.P{1}(:)) - [-2 / 0.3; -3; -1]) < 1e-9);
asserts.istrue(abs(gzx.K + 4) < 1e-9);
%=============================================================================
identifier = '';
try
  pade(-1, 2);
catch e
  identifier = e.identifier;
end
asserts.isequal(identifier, 'Nelson:validators:mustBeNonnegative');
identifier = '';
try
  pade(1, 2.5);
catch e
  identifier = e.identifier;
end
asserts.isequal(identifier, 'Nelson:validators:mustBeInteger');
asserts.checkerror('pade(tf(1, [1 1], 0.1), 2)', sprintf(_('%s expected.'), 'Continuous-time model'));
msg = sprintf(_('Wrong size for argument #%d: %s expected.'), 2, 'scalar');
asserts.checkerror('pade(tf(1, [1 1]), [1 2])', msg);
asserts.checkerror('pade(tf(1, [1 1]), 1, 1)', _('Wrong number of input arguments.'));
msg = sprintf(_('Wrong value for argument #%d: %s expected.'), 2, 'nonnegative integers or Inf');
asserts.checkerror('pade(tf(1, [1 1]), -1)', msg);
%=============================================================================
