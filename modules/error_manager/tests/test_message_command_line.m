%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 32-->
skip_testsuite((strcmp(getenv('NELSON_PORTABLE_TEST_RUN'), '1') || iswasm()), ...
  'Native nelson-cli is not available in the portable runtime.');
binpath = modulepath('nelson', 'bin');
if ispc()
  nelson_exe = ['"', binpath, '/nelson-cli', '"'];
else
  nelson_exe = [binpath, '/nelson-cli'];
end
%=============================================================================
% a message of the error catalog reads the same in a session started with -e
expected = getString(message('Nelson:camdolly:invalidTargetMode'));
command = 'disp(getString(message(''Nelson:camdolly:invalidTargetMode''))), exit';
[status, output] = system([nelson_exe, ' --noipc --quiet -e "', command, '"'], 120);
asserts.isequal(status, 0);
asserts.istrue(contains(output, expected));
%=============================================================================
