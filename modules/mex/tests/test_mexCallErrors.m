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
asserts.istrue(copyfile('mexCallErrors.c', test_dir));
cd(test_dir);
mex('mexCallErrors.c');
addpath(pwd());
%=============================================================================
asserts.isequal(mexCallErrors(1), 1);
asserts.checkerror('mexCallErrors(2)', 'expected');
msg = sprintf(_('Undefined variable or function: %s'), 'no_such_function_name');
asserts.checkerror('mexCallErrors(3)', msg);
%=============================================================================
ME = MException('a:b', 'text');
asserts.isequal(mexCallErrors(4, ME), 'a:b');
%=============================================================================
global mexCallErrorsVariable;
mexCallErrorsVariable = 5;
asserts.isequal(mexCallErrors(5), 105);
%=============================================================================
function r = callInFunction()
  global mexCallErrorsGlobal;
  mexCallErrorsGlobal = 7;
  mexCallErrorsVariable = 8;
  r = mexCallErrors(5);
end
asserts.isequal(callInFunction(), 8);
%=============================================================================
asserts.isequal(mexCallErrors(6, struct()), [1 0 0 0]);
asserts.isequal(mexCallErrors(6, @sin), [0 1 1 0]);
asserts.isequal(mexCallErrors(6, ME), [0 0 0 1]);
asserts.isequal(mexCallErrors(6, datetime(2020, 1, 1)), [0 0 0 1]);
%=============================================================================
