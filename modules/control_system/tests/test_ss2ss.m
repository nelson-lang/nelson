%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
A = [-1 2; 0 -3];
B = [1; 1];
C = [1 0];
D = 0.5;
sys = ss(A, B, C, D);
T = [1 1; 0 2];
sysT = ss2ss(sys, T);
asserts.istrue(isa(sysT, 'ss'));
asserts.istrue(norm(sysT.A - [-1 0; 0 -3]) < 1e-12);
asserts.istrue(norm(sysT.B - [2; 2]) < 1e-12);
asserts.istrue(norm(sysT.C - [1 -0.5]) < 1e-12);
asserts.isequal(sysT.D, D);
asserts.isequal(sysT.Ts, 0);
%=============================================================================
% the input-output behavior is unchanged
asserts.istrue(abs(dcgain(sysT) - dcgain(sys)) < 1e-12);
asserts.istrue(norm(sort(eig(sysT.A)) - sort(eig(A))) < 1e-12);
s = 2i;
H = C * ((s * eye(2) - A) \ B) + D;
HT = sysT.C * ((s * eye(2) - sysT.A) \ sysT.B) + sysT.D;
asserts.istrue(abs(H - HT) < 1e-12);
%=============================================================================
% identity transformation
sysI = ss2ss(sys, eye(2));
asserts.isequal(sysI.A, A);
asserts.isequal(sysI.B, B);
asserts.isequal(sysI.C, C);
%=============================================================================
% the inverse transformation gives the original model back
sysBack = ss2ss(sysT, inv(T));
asserts.istrue(norm(sysBack.A - A) < 1e-12);
asserts.istrue(norm(sysBack.B - B) < 1e-12);
asserts.istrue(norm(sysBack.C - C) < 1e-12);
%=============================================================================
% discrete-time model, several inputs and outputs
sysd = ss([0.5 0.1; 0 0.2], [1 0; 0 1], [1 1; 0 1], zeros(2), 0.1);
sysdT = ss2ss(sysd, [2 0; 1 1]);
asserts.isequal(sysdT.Ts, 0.1);
asserts.isequal(size(sysdT.B), [2 2]);
asserts.isequal(size(sysdT.C), [2 2]);
asserts.istrue(norm(sort(eig(sysdT.A)) - [0.2; 0.5]) < 1e-12);
%=============================================================================
asserts.checkerror('ss2ss(1, 1)', sprintf(_('%s expected.'), 'State-space model'));
asserts.checkerror('ss2ss(tf(1, [1 1]), 1)', sprintf(_('%s expected.'), 'State-space model'));
msg = sprintf(_('Wrong size for argument #%d: %s expected.'), 2, 'square matrix with as many rows as states');
asserts.checkerror('ss2ss(ss([-1 2; 0 -3], [1; 1], [1 0], 0), eye(3))', msg);
msg = sprintf(_('Wrong value for argument #%d: %s expected.'), 2, 'invertible matrix');
asserts.checkerror('ss2ss(ss([-1 2; 0 -3], [1; 1], [1 0], 0), [1 1; 1 1])', msg);
%=============================================================================
