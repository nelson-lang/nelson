%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--CLI MODE-->
% A figure that cannot be drawn because the Windows session is disconnected skips the test.
test_file = [[tempdir(), ''], 'test_run_session_disconnected_', createGUID(), '.m'];
result_file = [[tempdir(), ''], 'test_run_session_disconnected_', createGUID(), '.json'];
cleanupTestFile = onCleanup(@() removeTemporaryFile(test_file)); %#ok<NLS0004>
cleanupResult = onCleanup(@() removeTemporaryFile(result_file)); %#ok<NLS0004>
filewrite(test_file, {['error(''Nelson:graphics:figureSessionDisconnected'', ', ...
                      '''Cannot draw the figure: the Windows session is disconnected.'');']});
evalc('status = test_run(test_file, result_file);');
asserts.istrue(status);
results = jsondecode(result_file, '-file');
testCase = results.tests_list.test_cases_list;
asserts.isequal(testCase.status, 'Skip');
asserts.istrue(contains(testCase.msg, 'disconnected'));
%=============================================================================
% Any other error still fails the test.
filewrite(test_file, {['error(''Nelson:graphics:figurePageUnavailable'', ', ...
                      '''Cannot draw the figure: its page did not answer in time.'');']});
evalc('status = test_run(test_file, result_file);');
asserts.isfalse(status);
results = jsondecode(result_file, '-file');
asserts.isequal(results.tests_list.test_cases_list.status, 'Fail');
%=============================================================================
function removeTemporaryFile(filename)
  if isfile(filename)
    rmfile(filename);
  end
end
%=============================================================================
