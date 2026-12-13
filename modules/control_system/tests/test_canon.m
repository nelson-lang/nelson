%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
A = [-1 5 0; -5 -1 0; 0 0 -3];
P = [1 2 3; 0 1 2; 1 0 1];
A = P \ A * P;
B = [1; 2; 3];
C = [1 0 1];
D = 0.5;
sys = ss(A, B, C, D);
%=============================================================================
% modal form: 1-by-1 blocks for real poles, 2-by-2 blocks for complex pairs
[csys, T] = canon(sys, 'modal');
asserts.istrue(isa(csys, 'ss'));
Am = csys.A;
asserts.istrue(norm(T * A / T - Am) < 1e-10);
asserts.istrue(norm(T * B - csys.B) < 1e-10);
asserts.istrue(norm(C / T - csys.C) < 1e-10);
asserts.isequal(csys.D, D);
asserts.istrue(norm(sort(real(eig(Am))) - [-3; -1; -1]) < 1e-10);
% structure of the blocks
k = find(abs(diag(Am) + 3) < 1e-10);
asserts.isequal(numel(k), 1);
others = setdiff(1:3, k);
asserts.istrue(norm(Am(k, others)) < 1e-12);
asserts.istrue(norm(Am(others, k)) < 1e-12);
block = Am(others, others);
asserts.istrue(norm(block - [-1 5; -5 -1]) < 1e-10);
%=============================================================================
% modal is the default form
[csys2, T2] = canon(sys);
asserts.isequal(csys2.A, csys.A);
asserts.isequal(T2, T);
csys3 = canon(sys, 'modal', 1e10);
asserts.istrue(norm(sort(real(eig(csys3.A))) - [-3; -1; -1]) < 1e-10);
%=============================================================================
% companion form: the characteristic polynomial is in the last column
[csys, T] = canon(sys, 'companion');
p = poly(A);
asserts.istrue(norm(csys.A(:, 1:2) - [0 0; 1 0; 0 1]) == 0);
asserts.istrue(norm(csys.A(:, 3) + flipud(p(2:end)')) < 1e-9);
asserts.isequal(csys.B, [1; 0; 0]);
asserts.istrue(norm(T * A / T - csys.A) < 1e-9);
asserts.istrue(norm(C / T - csys.C) < 1e-9);
% same transfer function
s = 1.5i;
H = C * ((s * eye(3) - A) \ B) + D;
Hc = csys.C * ((s * eye(3) - csys.A) \ csys.B) + csys.D;
asserts.istrue(abs(H - Hc) < 1e-9);
%=============================================================================
% transfer function: the transformation is not available
[csys, T] = canon(tf([1 2], [1 4 3]), 'modal');
asserts.istrue(isa(csys, 'ss'));
asserts.istrue(isempty(T));
asserts.istrue(norm(sort(diag(csys.A)) - [-3; -1]) < 1e-10);
asserts.istrue(abs(csys.A(1, 2)) + abs(csys.A(2, 1)) < 1e-12);
%=============================================================================
% discrete-time model keeps its sample time
sysd = ss([0.5 1; 0 0.2], [0; 1], [1 0], 0, 0.1);
csysd = canon(sysd, 'modal');
asserts.isequal(csysd.Ts, 0.1);
asserts.istrue(norm(sort(diag(csysd.A)) - [0.2; 0.5]) < 1e-12);
%=============================================================================
% static gain
[csys, T] = canon(ss(2));
asserts.isequal(csys.D, 2);
asserts.istrue(isempty(T));
%=============================================================================
asserts.checkerror('canon(1)', sprintf(_('%s expected.'), 'LTI model'));
asserts.checkerror('canon(ss(-1, 1, 1, 0), ''other'')', sprintf(_('%s expected.'), '''modal'' or ''companion'''));
msg = _('The system must be controllable from the first input.');
asserts.checkerror('canon(ss([1 0; 0 2], [0; 1], [1 1], 0), ''companion'')', msg);
msg = sprintf(_('Wrong value for argument #%d: %s expected.'), 3, 'real scalar greater than or equal to 1');
asserts.checkerror('canon(ss(-1, 1, 1, 0), ''modal'', 0.5)', msg);
%=============================================================================
