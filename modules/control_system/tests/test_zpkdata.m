%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
sys = tf([2 4], [1 3 2]);
[z, p, k] = zpkdata(sys);
asserts.istrue(iscell(z));
asserts.istrue(iscell(p));
asserts.isequal(size(z), [1 1]);
asserts.isequal(size(p), [1 1]);
asserts.istrue(abs(z{1} - (-2)) < 1e-12);
asserts.istrue(norm(sort(p{1}) - [-2; -1]) < 1e-12);
asserts.isequal(size(p{1}), [2 1]);
asserts.isequal(k, 2);
%=============================================================================
[z, p, k, Ts] = zpkdata(sys);
asserts.isequal(Ts, 0);
[z, p, k, Ts] = zpkdata(tf([1 0.5], [1 -0.5], 0.1));
asserts.isequal(Ts, 0.1);
asserts.istrue(abs(z{1} + 0.5) < 1e-12);
asserts.istrue(abs(p{1} - 0.5) < 1e-12);
asserts.isequal(k, 1);
%=============================================================================
% vector form for single-input single-output models
[z, p, k] = zpkdata(sys, 'v');
asserts.istrue(isnumeric(z));
asserts.istrue(isnumeric(p));
asserts.istrue(abs(z - (-2)) < 1e-12);
asserts.isequal(size(p), [2 1]);
asserts.isequal(k, 2);
%=============================================================================
% zero-pole-gain model
sysz = zpk([-1 -2], [-3 -4 -5], 2);
[z, p, k] = zpkdata(sysz, 'v');
asserts.isequal(size(z), [2 1]);
asserts.isequal(size(p), [3 1]);
asserts.isequal(sort(z), [-2; -1]);
asserts.isequal(sort(p), [-5; -4; -3]);
asserts.isequal(k, 2);
[z, p, k] = zpkdata(sysz);
asserts.istrue(iscell(z));
asserts.isequal(size(z{1}), [2 1]);
%=============================================================================
% static gain
[z, p, k] = zpkdata(tf(3, 1), 'v');
asserts.isequal(size(z), [0 1]);
asserts.isequal(size(p), [0 1]);
asserts.isequal(k, 3);
%=============================================================================
% state-space model with several inputs and outputs
syss = ss([-1 0; 0 -2], [1 0; 1 1], [1 0; 0 1], zeros(2));
[z, p, k] = zpkdata(syss);
asserts.isequal(size(z), [2 2]);
asserts.isequal(size(p), [2 2]);
asserts.isequal(k, [1 0; 1 1]);
asserts.istrue(abs(p{1, 1} + 1) < 1e-12);
asserts.istrue(abs(p{2, 2} + 2) < 1e-12);
asserts.isequal(size(z{1, 2}), [0 1]);
% the vector flag has no effect on models with several inputs or outputs
[z, p, k] = zpkdata(syss, 'v');
asserts.istrue(iscell(z));
%=============================================================================
% the data builds the same model again
[z, p, k] = zpkdata(sys, 'v');
num = k * poly(z);
den = poly(p);
asserts.istrue(norm(num - [2 4]) < 1e-12);
asserts.istrue(norm(den - [1 3 2]) < 1e-12);
%=============================================================================
asserts.checkerror('zpkdata(1)', sprintf(_('%s expected.'), 'LTI model'));
msg = sprintf(_('Wrong value for argument #%d: %s expected.'), 2, '''v''');
asserts.checkerror('zpkdata(tf(1, [1 1]), ''x'')', msg);
%=============================================================================
