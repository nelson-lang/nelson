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
asserts.istrue(copyfile('mexArrayInfo.c', test_dir));
asserts.istrue(copyfile('mexArrayInfo.c', [test_dir, '/mexArrayInfoR.c']));
cd(test_dir);
mex('mexArrayInfo.c');
mex('-R2018a', 'mexArrayInfoR.c');
addpath(pwd());
%=============================================================================
asserts.isequal(mexArrayInfo(zeros(2, 3, 4)), [2 12 8 0 1]);
asserts.isequal(mexArrayInfo(zeros(2, 3)), [2 3 8 0 1]);
asserts.isequal(mexArrayInfo(@sin)(4), 1);
%=============================================================================
[info, name] = mexArrayInfo(sparse([1 0 2]));
asserts.isequal(name, 'double');
[info, name] = mexArrayInfo(sparse([true false]));
asserts.isequal(name, 'logical');
%=============================================================================
z = [1+2i 3; 4 5i];
[info, name, copy] = mexArrayInfo(z);
asserts.isequal(info(3), 8);
asserts.isequal(copy, z);
[info, name, copy] = mexArrayInfoR(z);
asserts.isequal(info(3), 16);
asserts.isequal(copy, z);
%=============================================================================
