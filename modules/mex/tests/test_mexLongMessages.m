%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ENGLISH IMPOSED-->
skip_testsuite(~findcmake(), 'C toolchain (cmake) not available')
if ispc() && ~havecompiler()
  configuremsvc();
end
%=============================================================================
if exist('mexLongMessages') == 0
  test_dir = tempname();
  mkdir(test_dir);
  status = copyfile('mexLongMessages.c', test_dir);
  asserts.istrue(status);
  cd(test_dir);
  mex('mexLongMessages.c');
  addpath(pwd())
end
%=============================================================================
% Messages longer than the first 1024-byte buffer are printed in full.
EXPECTED = [repmat('a', 1, 3000), '|3000'];
%=============================================================================
R = evalc('mexLongMessages()');
asserts.isequal(R, [EXPECTED, char(10)]);
%=============================================================================
lastwarn('');
evalc('mexLongMessages(1)');
[msg, id] = lastwarn();
asserts.isequal(id, 'mexLongMessages:warning');
asserts.isequal(msg, EXPECTED);
%=============================================================================
M = [];
try
  mexLongMessages(2);
catch
  M = lasterror();
end
asserts.isequal(M.identifier, 'mexLongMessages:error');
asserts.isequal(M.message, EXPECTED);
%=============================================================================
