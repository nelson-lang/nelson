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
% repmat of handle objects tiles references to the same objects.
%=============================================================================
d = [tempdir(), 'repmat_handle_', createGUID()];
mkdir(d);
filewrite([d, '/RepH.m'], ["classdef RepH < handle"; "  properties"; "    p = 0;"; "  end"; "end"]);
filewrite([d, '/RepHScalar.m'], ["classdef RepHScalar < handle & nelson.mixin.Scalar"; "end"]);
addpath(d);
%=============================================================================
a = RepH();
a.p = 2;
R = repmat(a, 2, 3);
assert_isequal(class(R), 'RepH');
assert_isequal(size(R), [2 3]);
assert_isequal([R.p], 2 * ones(1, 6));
R(2, 3).p = 9;
assert_isequal(a.p, 9);
assert_isequal([R.p], 9 * ones(1, 6));
assert_istrue(all(R == a, 'all'));
%=============================================================================
h = [RepH(), RepH()];
h(2).p = 5;
Q = repmat(h, 2, 2);
assert_isequal(size(Q), [2 4]);
assert_isequal([Q.p], [0 0 5 5 0 0 5 5]);
N = repmat(h, [1 1 2]);
assert_isequal(size(N), [1 2 2]);
assert_isequal([N.p], [0 5 0 5]);
assert_isequal(size(repmat(a, [2 1 3])), [2 1 3]);
S = repmat(a, 1);
assert_istrue(S == a);
%=============================================================================
E = repmat(a, 0, 3);
assert_isequal(class(E), 'RepH');
assert_isequal(size(E), [0 3]);
E = repmat(RepH.empty(), 2, 2);
assert_isequal(class(E), 'RepH');
assert_isequal(size(E), [0 0]);
%=============================================================================
clear R Q N S E
assert_istrue(isvalid(a));
assert_isequal(a.p, 9);
%=============================================================================
assert_checkerror('repmat(RepHScalar(), 1, 2)', '''RepHScalar'' objects can only be scalar.');
assert_isequal(class(repmat(RepHScalar(), 1, 1)), 'RepHScalar');
%=============================================================================
rmpath(d);
clear a h RepH RepHScalar
rmdir(d, 's');
%=============================================================================
