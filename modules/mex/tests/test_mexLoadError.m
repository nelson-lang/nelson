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
% a MEX file that cannot be loaded gives the reason when it is called
test_dir = tempname();
mkdir(test_dir);
filename = [test_dir, '/brokenMexFile.', mexext()];
filewrite(filename, 'not a library');
addpath(test_dir);
commands = {'brokenMexFile', 'x = brokenMexFile(1);', 'feval(''brokenMexFile'', 1)', 'f = @brokenMexFile; f(1)'};
for k = 1:numel(commands)
  identifier = '';
  message = '';
  try
    eval(commands{k});
  catch ME
    identifier = ME.identifier;
    message = ME.message;
  end
  asserts.isequal(identifier, 'Nelson:mex:cannotLoadFile');
  asserts.istrue(contains(message, ['brokenMexFile.', mexext()]));
end
asserts.isequal(exist('brokenMexFile'), 3);
%=============================================================================
% the call works once the file is replaced
skip_testsuite(~findcmake(), 'C toolchain (cmake) not available')
if ispc() && ~havecompiler()
  configuremsvc();
end
asserts.istrue(copyfile('mexSparseIndices.c', [test_dir, '/brokenMexFile.c']));
cd(test_dir);
mex('-largeArrayDims', 'brokenMexFile.c');
asserts.isequal(brokenMexFile(sparse([1 0; 2 3])), [0 2 3]);
%=============================================================================
