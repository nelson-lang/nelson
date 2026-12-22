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
asserts.istrue(copyfile('mexStructFields.c', test_dir));
cd(test_dir);
mex('mexStructFields.c');
addpath(pwd());
%=============================================================================
s.a = 1;
s.b.c = 2;
[r, checks, copy, inner] = mexStructFields(s);
asserts.isequal(checks, [1 1 2 1 4 4 1 1 1 3]);
asserts.isequal(fieldnames(r), {'x'; 'z'});
asserts.isequal(size(r), [1 2]);
asserts.isequal({r.x}, {6, []});
asserts.isequal({r.z}, {[], 8});
asserts.isequal(size(copy), [1 3]);
asserts.isequal({copy.x}, {5, [], s});
asserts.isequal(inner.b.c, 9);
asserts.isequal(inner.a, 1);
asserts.isequal(s.b.c, 2);
%=============================================================================
