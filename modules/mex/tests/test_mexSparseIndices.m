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
asserts.istrue(copyfile('mexSparseIndices.c', test_dir));
asserts.istrue(copyfile('mexSparseNzmax.c', test_dir));
asserts.istrue(copyfile('mexSparseStoredZeros.c', test_dir));
cd(test_dir);
mex('mexSparseIndices.c');
mex('mexSparseNzmax.c');
mex('mexSparseStoredZeros.c');
addpath(pwd());
%=============================================================================
S = sparse([1 0; 2 3]);
[jc, ir, nz, R] = mexSparseIndices(S);
asserts.isequal(jc, [0 2 3]);
asserts.isequal(ir, [0 1 1]);
asserts.isequal(nz, 3);
asserts.isequal(R, S);
%=============================================================================
% logical and complex values
S = sparse([true false false; false false true]);
[jc, ir, nz, R] = mexSparseIndices(S);
asserts.isequal(jc, [0 1 1 2]);
asserts.isequal(ir, [0 1]);
asserts.isequal(R, S);
S = sparse([1+2i 0; 0 3]);
[jc, ir, nz, R] = mexSparseIndices(S);
asserts.isequal(jc, [0 1 2]);
asserts.isequal(ir, [0 1]);
asserts.isequal(R, S);
%=============================================================================
% no nonzero element, no column, spare room
[jc, ir, nz, R] = mexSparseIndices(sparse(3, 2));
asserts.isequal(jc, [0 0 0]);
asserts.isequal(numel(ir), 0);
asserts.isequal(nz, 1);
asserts.isequal(R, sparse(3, 2));
asserts.isequal(mexSparseIndices(sparse(3, 0)), 0);
[jc, ir, nz] = mexSparseIndices(sparse(1, 1, 5, 3, 2, 10));
asserts.isequal(jc, [0 1 1]);
asserts.isequal(nz, 10);
%=============================================================================
% fewer elements than nzmax in the returned matrix
R = mexSparseNzmax();
asserts.isequal(R, sparse([3 4], [1 3], [5+1i 6+2i], 4, 3));
asserts.isequal(nnz(R), 2);
%=============================================================================
% stored zeros returned by a MEX function are kept, another MEX function can fill them
S = sparse([1 2 3 3], [1 2 3 1], [5 6 7 8]);
Z = mexSparseStoredZeros(S, 0);
asserts.isequal(nnz(Z), 0);
asserts.istrue(isequal(Z, sparse(3, 3)));
asserts.istrue(isequal(sparse(3, 3), Z));
asserts.istrue(isequaln(Z, sparse(3, 3)));
asserts.istrue(isequalto(Z, sparse(3, 3)));
asserts.isfalse(isequal(Z, S));
[R, stored] = mexSparseStoredZeros(Z, 2);
asserts.isequal(stored, 4);
asserts.isequal(R, sparse([1 2 3 3], [1 2 3 1], [2 2 2 2]));
%=============================================================================
