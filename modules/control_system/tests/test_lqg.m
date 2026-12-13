%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
skip_testsuite(~ismodule('slicot'), 'SLICOT is not installed');
%=============================================================================
A = [0 1 0; 0 0 1; 1 0 0];
B = [0.3 1; 0 1; -0.3 0.9];
C = [1.9 1.3 1];
D = [0.53 -0.61];
sys = ss(A, B, C, D);
nx = 3;
nu = 2;
ny = 1;
QXU = blkdiag(0.1 * eye(nx), eye(nu));
QWV = blkdiag(eye(nx), 1);
%=============================================================================
% regulator
[reg, info] = lqg(sys, QXU, QWV);
asserts.istrue(isa(reg, 'ss'));
asserts.isequal(size(reg.A), [nx nx]);
asserts.isequal(size(reg.B), [nx ny]);
asserts.isequal(size(reg.C), [nu nx]);
asserts.isequal(reg.D, zeros(nu, ny));
asserts.isequal(reg.Ts, 0);
asserts.isequal(fieldnames(info), {'Kx'; 'Kw'; 'Ki'; 'L'; 'Mx'; 'Mw'});
asserts.isequal(size(info.Kx), [nu nx]);
asserts.isequal(size(info.L), [nx ny]);
asserts.istrue(isempty(info.Ki));
asserts.istrue(isempty(info.Kw));
asserts.istrue(isempty(info.Mx));
asserts.istrue(isempty(info.Mw));
% the gains are those of the separate designs
K = lqr(A, B, 0.1 * eye(nx), eye(nu));
asserts.istrue(norm(K - info.Kx) < 1e-9);
L = lqe(A, eye(nx), C, eye(nx), 1);
asserts.istrue(norm(L - info.L) < 1e-9);
% separation principle: with positive feedback, the closed-loop poles are
% the poles of the state-feedback loop and of the estimator
Acl = [A, B * reg.C; reg.B * C, reg.A + reg.B * D * reg.C];
p1 = poly(eig(Acl));
p2 = poly([eig(A - B * info.Kx); eig(A - info.L * C)]);
asserts.istrue(norm(p1 - p2) / norm(p2) < 1e-9);
asserts.istrue(max(real(eig(Acl))) < 0);
%=============================================================================
% cross terms in the weights and in the noise covariance
QXU2 = QXU;
QXU2(1, 4) = 0.05;
QXU2(4, 1) = 0.05;
QWV2 = [eye(nx), 0.2 * ones(nx, 1); 0.2 * ones(1, nx), 1];
[reg, info] = lqg(sys, QXU2, QWV2);
K = lqr(A, B, QXU2(1:nx, 1:nx), QXU2(nx + 1:end, nx + 1:end), QXU2(1:nx, nx + 1:end));
asserts.istrue(norm(K - info.Kx) < 1e-9);
Acl = [A, B * reg.C; reg.B * C, reg.A + reg.B * D * reg.C];
p1 = poly(eig(Acl));
p2 = poly([eig(A - B * info.Kx); eig(A - info.L * C)]);
asserts.istrue(norm(p1 - p2) / norm(p2) < 1e-9);
%=============================================================================
% servo controller with integral action, inputs [r; y]
QI = 2;
[reg2, info2] = lqg(sys, QXU, QWV, QI);
asserts.isequal(size(reg2.A), [nx + ny, nx + ny]);
asserts.isequal(size(reg2.B), [nx + ny, 2 * ny]);
asserts.isequal(size(reg2.C), [nu, nx + ny]);
asserts.isequal(size(info2.Ki), [nu ny]);
Br = reg2.B(:, 1);
By = reg2.B(:, 2);
Acl = [A, B * reg2.C; By * C, reg2.A + By * D * reg2.C];
Bcl = [zeros(nx, 1); Br];
Ccl = [C, D * reg2.C];
asserts.istrue(max(real(eig(Acl))) < 0);
% the integrator removes the steady-state tracking error
asserts.istrue(abs(-Ccl * (Acl \ Bcl) - 1) < 1e-8);
reg2b = lqg(sys, QXU, QWV, QI, '2dof');
asserts.isequal(reg2b.A, reg2.A);
asserts.isequal(reg2b.B, reg2.B);
%=============================================================================
% servo controller driven by the error e = r - y
reg1 = lqg(sys, QXU, QWV, QI, '1dof');
asserts.isequal(size(reg1.B), [nx + ny, ny]);
asserts.istrue(norm(reg1.A - reg2.A) < 1e-12);
Acl = [A, B * reg1.C; -reg1.B * C, reg1.A - reg1.B * D * reg1.C];
Bcl = [zeros(nx, 1); reg1.B];
asserts.istrue(max(real(eig(Acl))) < 0);
asserts.istrue(abs(-Ccl * (Acl \ Bcl) - 1) < 1e-8);
%=============================================================================
% discrete-time plant, delayed estimator
Ad = [1 0.1 0; 0 1 0.1; 0.1 0 1];
Bd = [0.03 0.1; 0 0.1; -0.03 0.09];
sysd = ss(Ad, Bd, C, D, 0.1);
[regd, infod] = lqg(sysd, QXU, QWV2);
asserts.isequal(regd.Ts, 0.1);
asserts.isequal(regd.D, zeros(nu, ny));
asserts.isequal(size(infod.Mx), [nx ny]);
asserts.isequal(size(infod.Mw), [nx ny]);
asserts.isequal(size(infod.Kw), [nu nx]);
asserts.istrue(norm(infod.L - (Ad * infod.Mx + infod.Mw)) < 1e-9);
K = dlqr(Ad, Bd, 0.1 * eye(nx), eye(nu));
asserts.istrue(norm(K - infod.Kx) < 1e-9);
Acl = [Ad, Bd * regd.C; regd.B * C, regd.A + regd.B * D * regd.C];
p2 = poly([eig(Ad - Bd * infod.Kx); eig(Ad - infod.L * C)]);
asserts.istrue(norm(poly(eig(Acl)) - p2) / norm(p2) < 1e-9);
asserts.istrue(max(abs(eig(Acl))) < 1);
%=============================================================================
% discrete-time plant, current estimator
[regc, infoc] = lqg(sysd, QXU, QWV2, 'current');
asserts.istrue(norm(regc.D) > 0);
asserts.istrue(norm(infoc.Kx - infod.Kx) < 1e-12);
asserts.istrue(norm(infoc.L - infod.L) < 1e-12);
Su = inv(eye(nu) - regc.D * D);
Ux = Su * regc.D * C;
Ur = Su * regc.C;
Acl = [Ad + Bd * Ux, Bd * Ur; regc.B * (C + D * Ux), regc.A + regc.B * D * Ur];
asserts.istrue(norm(poly(eig(Acl)) - p2) / norm(p2) < 1e-9);
%=============================================================================
% discrete-time servo controller with the current estimator
regs = lqg(sysd, QXU, QWV2, QI, '2dof', 'current');
asserts.isequal(size(regs.B), [nx + ny, 2 * ny]);
asserts.isequal(size(regs.D), [nu, 2 * ny]);
Br = regs.B(:, 1);
By = regs.B(:, 2);
Dy = regs.D(:, 2);
Su = inv(eye(nu) - Dy * D);
Ux = Su * Dy * C;
Ur = Su * regs.C;
Acl = [Ad + Bd * Ux, Bd * Ur; By * (C + D * Ux), regs.A + By * D * Ur];
Bcl = [zeros(nx, 1); Br];
Ccl = [C + D * Ux, D * Ur];
asserts.istrue(max(abs(eig(Acl))) < 1);
asserts.istrue(abs(Ccl * ((eye(size(Acl)) - Acl) \ Bcl) - 1) < 1e-8);
regs1 = lqg(sysd, QXU, QWV2, QI, '1dof', 'current');
asserts.isequal(size(regs1.B), [nx + ny, ny]);
asserts.isequal(size(regs1.D), [nu, ny]);
%=============================================================================
% transfer function plant
g = tf(1, [1 1 0]);
[regt, infot] = lqg(g, eye(3), eye(3));
asserts.isequal(size(regt.A), [2 2]);
asserts.isequal(size(infot.Kx), [1 2]);
%=============================================================================
asserts.checkerror('lqg(1, 1, 1)', sprintf(_('%s expected.'), 'LTI model'));
msg = sprintf(_('Wrong size for argument #%d: %s expected.'), 2, '2-by-2 matrix');
asserts.checkerror('lqg(ss(-1, 1, 1, 0), eye(3), eye(2))', msg);
msg = sprintf(_('Wrong size for argument #%d: %s expected.'), 3, '2-by-2 matrix');
asserts.checkerror('lqg(ss(-1, 1, 1, 0), eye(2), eye(3))', msg);
msg = sprintf(_('Wrong size for argument #%d: %s expected.'), 4, '1-by-1 matrix');
asserts.checkerror('lqg(ss(-1, 1, 1, 0), eye(2), eye(2), eye(2))', msg);
msg = sprintf(_('Wrong value for argument #%d: %s expected.'), 2, 'symmetric matrix');
asserts.checkerror('lqg(ss(-1, 1, 1, 0), [1 2; 0 1], eye(2))', msg);
msg = sprintf(_('Wrong value for argument #%d: %s expected.'), 5, '''1dof'', ''2dof'' or ''current''');
asserts.checkerror('lqg(ss(-1, 1, 1, 0), eye(2), eye(2), 1, ''other'')', msg);
msg = _('The ''current'' option requires a discrete-time model.');
asserts.checkerror('lqg(ss(-1, 1, 1, 0), eye(2), eye(2), ''current'')', msg);
%=============================================================================
