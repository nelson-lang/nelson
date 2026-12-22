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
asserts.istrue(copyfile('mexUnsetFields.c', test_dir));
cd(test_dir);
mex('mexUnsetFields.c');
addpath(pwd());
%=============================================================================
% elements added by an assignment to another field
s = struct('x', {1, []});
s(4).y = 2;
asserts.isequal(mexUnsetFields(s), [0 0 1 1]);
asserts.isequal(s(3).x, []);
asserts.isequal({s.x}, {1, [], [], []});
s(3).x = [];
asserts.isequal(mexUnsetFields(s), [0 0 0 1]);
%=============================================================================
% matrix growth
m = struct('x', 1);
m(2, 2).x = 4;
asserts.isequal(mexUnsetFields(m), [0 1 1 0]);
%=============================================================================
% a field read then stored elsewhere is an ordinary empty array
t.x = s(4).x;
asserts.isequal(mexUnsetFields(t), 0);
v = s(4);
u.x = v.x;
asserts.isequal(mexUnsetFields(u), 0);
list = {s.x};
asserts.isequal(mexUnsetFields(struct('x', {list})), 0);
%=============================================================================
% structure created by a MEX function
[r, created, isStructure] = mexUnsetFields(s);
asserts.isequal(mexUnsetFields(created), 1);
asserts.isequal(created.a, []);
asserts.istrue(isStructure == 1);
% object of an old-style class
mkdir('@oldStyleClass');
filewrite('@oldStyleClass/oldStyleClass.m', ...
  sprintf('function r = oldStyleClass()\n  r = class(struct(''x'', 1), ''oldStyleClass'');\nend\n'));
rehash();
[r, created, isStructure] = mexUnsetFields(oldStyleClass());
asserts.istrue(isStructure == 1);
%=============================================================================
