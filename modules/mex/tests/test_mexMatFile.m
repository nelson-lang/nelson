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
asserts.istrue(copyfile('mexMatFile.c', test_dir));
cd(test_dir);
mex('mexMatFile.c', '-lmat', '-lmx');
addpath(pwd());
%=============================================================================
s.x = [1 2; 3 4];
s.y = {'text', 5};
modes = {'w', 'w6', 'w7', 'w7.3'};
for k = 1:length(modes)
  filename = [test_dir, '/mexMatFile', num2str(k), '.mat'];
  [checks, b] = mexMatFile(filename, modes{k}, s, 1:3);
  asserts.isequal(checks([1:10, 12]), [1 0 0 0 0 0 0 2 1 2 0]);
  asserts.isequal(checks(13), double(~strcmp(modes{k}, 'w7.3')));
  asserts.isequal(b, s);
  r = load(filename);
  asserts.isequal(sort(fieldnames(r)), {'b'; 'g'});
  asserts.isequal(r.g, s);
end
%=============================================================================
