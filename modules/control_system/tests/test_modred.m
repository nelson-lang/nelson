%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
A = [-1 0 0; 0 -2 0; 0 0 -30];
B = [1; 1; 1];
C = [1 1 1];
D = 0;
sys = ss(A, B, C, D);
%=============================================================================
% default method: the DC gain is matched
rsys = modred(sys, 3);
asserts.istrue(isa(rsys, 'ss'));
asserts.isequal(size(rsys.A), [2 2]);
asserts.istrue(norm(rsys.A - [-1 0; 0 -2]) < 1e-12);
asserts.istrue(norm(rsys.B - [1; 1]) < 1e-12);
asserts.istrue(norm(rsys.C - [1 1]) < 1e-12);
asserts.istrue(abs(rsys.D - 1 / 30) < 1e-12);
asserts.istrue(abs(dcgain(rsys) - dcgain(sys)) < 1e-12);
%=============================================================================
rsys2 = modred(sys, 3, 'matchdc');
asserts.isequal(rsys2.A, rsys.A);
asserts.isequal(rsys2.D, rsys.D);
rsys3 = modred(sys, 3, 'MatchDC');
asserts.isequal(rsys3.D, rsys.D);
%=============================================================================
% truncation
tsys = modred(sys, 3, 'truncate');
asserts.isequal(tsys.A, [-1 0; 0 -2]);
asserts.isequal(tsys.B, [1; 1]);
asserts.isequal(tsys.C, [1 1]);
asserts.isequal(tsys.D, 0);
tsys2 = modred(sys, [false false true], 'Truncate');
asserts.isequal(tsys2.A, tsys.A);
%=============================================================================
% logical and index forms are equivalent
r1 = modred(sys, [2 3]);
r2 = modred(sys, [false true true]);
asserts.isequal(r1.A, r2.A);
asserts.isequal(r1.D, r2.D);
asserts.istrue(abs(r1.D - (1 / 2 + 1 / 30)) < 1e-12);
%=============================================================================
% coupled states
A = [-1 1; 2 -10];
B = [1; 2];
C = [1 3];
sys2 = ss(A, B, C, 0);
r = modred(sys2, 2);
asserts.istrue(abs(r.A - (-1 + 1 * 2 / 10)) < 1e-12);
asserts.istrue(abs(r.B - (1 + 1 * 2 / 10)) < 1e-12);
asserts.istrue(abs(r.C - (1 + 3 * 2 / 10)) < 1e-12);
asserts.istrue(abs(r.D - (3 * 2 / 10)) < 1e-12);
asserts.istrue(abs(dcgain(r) - (-C * (A \ B))) < 1e-12);
%=============================================================================
% nothing to eliminate
r0 = modred(sys, []);
asserts.isequal(r0.A, sys.A);
r0 = modred(sys, [false false false]);
asserts.isequal(r0.A, sys.A);
%=============================================================================
% all the states are eliminated: static gain
rs = modred(sys, 1:3);
asserts.isequal(size(rs.A, 1), 0);
asserts.istrue(abs(rs.D - (1 + 1 / 2 + 1 / 30)) < 1e-12);
%=============================================================================
% discrete-time model: x2[k + 1] = x2[k]
sysd = ss(0.5 * eye(2), [1; 1], [1 1], 0, 0.1);
rd = modred(sysd, 2);
asserts.isequal(rd.Ts, 0.1);
asserts.isequal(rd.A, 0.5);
asserts.istrue(abs(rd.D - 2) < 1e-12);
dcBefore = sysd.C * ((eye(2) - sysd.A) \ sysd.B) + sysd.D;
dcAfter = rd.C * ((1 - rd.A) \ rd.B) + rd.D;
asserts.istrue(abs(dcBefore - dcAfter) < 1e-12);
%=============================================================================
asserts.checkerror('modred(1, 1)', sprintf(_('%s expected.'), 'State-space model'));
msg = sprintf(_('Wrong value for argument #%d: %s expected.'), 2, 'valid state indices');
asserts.checkerror('modred(ss(-1, 1, 1, 0), 2)', msg);
msg = sprintf(_('Wrong size for argument #%d: %s expected.'), 2, 'logical vector with as many elements as states');
asserts.checkerror('modred(ss(-1, 1, 1, 0), [true false])', msg);
asserts.checkerror('modred(ss(-1, 1, 1, 0), 1, ''other'')', sprintf(_('%s expected.'), '''matchdc'' or ''truncate'''));
msg = _('Cannot match the DC gain: singular matrix. Use the ''truncate'' method.');
asserts.checkerror('modred(ss([-1 0; 0 0], [1; 1], [1 1], 0), 2)', msg);
%=============================================================================
