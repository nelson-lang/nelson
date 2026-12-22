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
asserts.istrue(copyfile('mexSparseIndices.c', [test_dir, '/withflags.c']));
asserts.istrue(copyfile('mexSparseIndices.c', [test_dir, '/withoutdir.c']));
asserts.istrue(copyfile('mexBlas.c', test_dir));
cd(test_dir);
S = sparse([1 0; 2 3]);
%=============================================================================
mex('-O', '-largeArrayDims', 'CFLAGS="$CFLAGS -DMEX_OPTIONS_TEST"', 'withflags.c');
addpath(pwd());
asserts.isequal(withflags(S), [0 2 3]);
%=============================================================================
mkdir('out');
mex('-outdir', 'out', 'withoutdir.c');
asserts.istrue(isfile(['out/withoutdir.', mexext()]));
asserts.isfalse(isfile(['withoutdir.', mexext()]));
addpath([pwd(), '/out']);
asserts.isequal(withoutdir(S), [0 2 3]);
msg = sprintf(_('Output directory not found: %s'), 'no_such_dir');
asserts.checkerror('mex(''-outdir'', ''no_such_dir'', ''withoutdir.c'')', msg);
%=============================================================================
mex('-largeArrayDims', 'mexBlas.c', '-lmwblas');
rehash();
[d, r, k] = mexBlas([1 2 -3]);
asserts.isequal([d r k], [14 -2 3]);
%=============================================================================
