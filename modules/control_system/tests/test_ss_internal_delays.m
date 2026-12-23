%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
c = ss(-1, 2, 3, 0);
c.InputDelay = 0.5;
f = feedback(c, 1);
asserts.isequal(f.InternalDelay, 0.5);
asserts.isequal(f.InputDelay, 0);
asserts.isequal(f.A, -7);
s = 2i;
H = 3 * 2 / (s + 1) * exp(-0.5 * s);
asserts.isapprox(evalfr(f, s), H / (1 + H), 1e-12);
asserts.isapprox(evalfr(c + 2, s), H + 2, 1e-12);
asserts.isapprox(evalfr(c * c, s), H ^ 2, 1e-12);
asserts.isequal(c.InputDelay, 0.5);
%=============================================================================
% a jump of the input goes around the loop after each delay
y = step(f, 0:0.25:2);
asserts.isapprox(y, [0; 0; 0; 1.3272; 2.3608; 2.2119; 0.5455; -1.4927; -1.7433], 2e-3);
%=============================================================================
% delays between each input and each output
m = ss([-1 0; 0 -2], eye(2), [1 2; 3 4], 0);
G = evalfr(m, 1i);
m.IODelay = [0 1; 2 0];
asserts.isequal(m.IODelay, [0 1; 2 0]);
asserts.isequal(sort(m.InternalDelay), [1; 2]);
asserts.isapprox(evalfr(m, 1i), G .* exp(-1i * [0 1; 2 0]), 1e-12);
asserts.checkerror('f.IODelay;', _('The internal delays of this model cannot be expressed as delays between inputs and outputs.'));
%=============================================================================
% operations that cannot take internal delays into account
asserts.checkerror('isstable(f);', _('This operation is not supported for models with internal delays.'));
asserts.checkerror('impulse(f);', _('This operation is not supported for models with internal delays.'));
asserts.isequal(minreal(f), f);
%=============================================================================
% in discrete time
c = ss(0.5, 2, 3, 0, 0.1);
c.InputDelay = 3;
f = feedback(c, 0.1);
asserts.isequal(f.InternalDelay, 3);
asserts.isapprox(impulse(f, 0.7), [0; 0; 0; 0; 60; 30; 15; 7.5], 1e-10);
asserts.isapprox(dcgain(feedback(ss(0.5, 1, 1, 0, 0.1), 1)), 2 / 3, 1e-12);
%=============================================================================
% a delay that is a multiple of the sample time stays exact
c = ss(-1, 2, 3, 0);
c.InputDelay = 0.8;
d = c2d(c, 0.4, 'tustin');
asserts.isequal(d.InputDelay, 2);
asserts.isapprox([d.A d.B d.C d.D], [2/3 2/3 2.5 1], 1e-12);
%=============================================================================
