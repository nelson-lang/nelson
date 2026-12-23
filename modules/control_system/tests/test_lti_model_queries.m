%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(order(tf(1, [1 2 3])), 2);
asserts.isequal(order(ss(5)), 0);
asserts.isequal(order(tf({1 0 3}, {[1 1] 1 [1 1]})), 1);
asserts.isequal(order(zpk(1, [2 3 4], 5)), 3);
asserts.isequal(nmodels(tf(1, [1 1])), 1);
%=============================================================================
asserts.istrue(isstable(tf(1, [1 1])));
asserts.isfalse(isstable(tf(1, [1 -1])));
asserts.isfalse(isstable(zpk([], [0 -1], 1)));
asserts.istrue(isstable(ss(0.5, 1, 1, 0, 0.1)));
asserts.isfalse(isstable(ss(-2, 1, 1, 0, 0.1)));
asserts.istrue(isstable(tf(5)));
asserts.istrue(isstable(1, [1 -0.5]));
%=============================================================================
asserts.istrue(isproper(tf([1 2], [1 3])));
asserts.isfalse(isproper(tf([1 2 3], [1 3])));
asserts.isfalse(isproper(zpk([1 2], [], 5)));
asserts.isfalse(isproper(inv(ss(-1, 1, 1, 0))));
[res, sys] = isproper(dss([1 0; 0 1], [1; 1], [1 1], 0, [1 0; 0 0]));
asserts.istrue(res);
asserts.isequal(order(sys), 1);
asserts.isapprox(dcgain(sys), -2, 1e-12);
%=============================================================================
sys = dss(-1, 2, 3, 4, 5, 0.1);
asserts.isequal(sys.E, 5);
asserts.isequal(sys.Ts, 0.1);
asserts.isapprox(evalfr(sys, 2), 3 * 2 / (5 * 2 + 1) + 4, 1e-12);
asserts.checkerror('dss(-1, 2, 3, 4, [1 2]);', _('Matrices A and E must have the same size.'));
%=============================================================================
G = conj(tf([1 2i], [1 1]));
asserts.isequal(G.Numerator{1}, [1 -2i]);
G = conj(zpk(1i, -1, 2));
asserts.isequal(G.Z{1}, -1i);
%=============================================================================
% a zero gain has an infinite inverse
G = inv(tf(0));
asserts.isequal(class(G), 'tf');
asserts.isfalse(isfinite(G.Numerator{1} / G.Denominator{1}));
asserts.isequal(class(inv(zpk(0))), 'zpk');
G = ss(-1, 1, 1, 0) / ss(0);
asserts.isequal(G.A, []);
asserts.isequal(G.D, NaN);
%=============================================================================
asserts.checkerror('tf([], []);', _('Coefficients cannot be empty.'));
asserts.checkerror('zpk(tf(1, [1 2]), ''inputn'', ''x'');', ...
  _('Properties cannot be set when converting a model. Use set instead.'));
G = tf(1, [1 1]);
G.Variable = 'p';
asserts.checkerror('G.Ts = 0.1;', sprintf(_('The variable ''%s'' does not match this sample time.'), 'p'));
G = tf({1 2}, {[1 1] [1 2]});
G.InputGroup = {1, 'n'};
asserts.isequal(G.InputGroup, {1, 'n'});
asserts.isequal(isprop(G, 'Notes'), [true true]);
asserts.isequal(impulse(tf(1, [1 0.5], 0.1), 0.2), [0; 10; -5]);
%=============================================================================
% z^-1: the coefficients are in ascending order and completed at the end
G = tf([1 0.5], [1 -0.2 0], 0.1, 'Variable', 'z^-1');
asserts.isequal(G.Numerator{1}, [1 0.5]);
asserts.isequal(G.Denominator{1}, [1 -0.2]);
G = tf(1, [1 1], 0.1, 'Variable', 'z^-1');
asserts.isequal(G.Numerator{1}, [1 0]);
asserts.isapprox(evalfr(G, 2), 1 / (1 + 1 / 2), 1e-12);
G.Numerator = 5;
asserts.isequal(G.Numerator{1}, [5 0]);
%=============================================================================
% one state for the outputs that share a denominator
asserts.isequal(order(ss(tf({1; 2}, {[1 1]; [1 1]}))), 1);
asserts.isequal(order(ss(tf({1; 2}, {[1 1]; [1 2]}))), 2);
%=============================================================================
