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
skip_testsuite(~findcmake(), 'C toolchain (cmake) not available')
if ispc() && ~havecompiler()
  configuremsvc();
end
%=============================================================================
test_dir = tempname();
mkdir(test_dir);
asserts.istrue(copyfile('mexLapack.c', test_dir));
cd(test_dir);
mex('-largeArrayDims', 'mexLapack.c', '-lmwlapack', '-lmwblas');
addpath(pwd());
%=============================================================================
A = [1 2 3; 4 5 6; 7 8 10];
b = [6; 15; 25];
[x, ipiv, sigma, info, rc] = mexLapack(A, b);
asserts.isapprox(x, [1; 1; 1], 1e-10);
asserts.isequal(ipiv, [3 3 3]);
asserts.isapprox(sigma, svd(A), 1e-10);
asserts.isequal(info, 0);
asserts.isapprox(rc, rcond(A), 1e-10);
%=============================================================================
