%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
% <--TIMEOUT 600-->
skip_testsuite(~findcmake(), 'C toolchain (cmake) not available')
if ispc() && ~havecompiler()
  configuremsvc();
end
%=============================================================================
test_dir = tempname();
mkdir(test_dir);
asserts.istrue(copyfile('mexLapackEigen.c', test_dir));
cd(test_dir);
mex('mexLapackEigen.c', '-lmwlapack');
addpath(pwd());
%=============================================================================
A = [2 1 0; 0 -3 4; 1 0 5];
S = [4 1 0; 1 3 1; 0 1 2];
[T, Z, sdim, w, m, info, V] = mexLapackEigen(A, S);
asserts.isequal(info, 0);
asserts.isequal(sdim, sum(real(eig(A)) < 0));
asserts.isapprox(Z * T * Z', A, 1e-10);
asserts.istrue(T(1, 1) < 0);
asserts.isequal(m, 2);
e = eig(S);
asserts.isapprox(w(1:2, 1), e(1:2), 1e-10);
asserts.isapprox(w(1:2, 2), e(1:2), 1e-10);
asserts.isapprox(S * V(:, 1:2), V(:, 1:2) * diag(e(1:2)), 1e-10);
%=============================================================================
