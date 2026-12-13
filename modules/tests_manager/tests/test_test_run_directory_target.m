%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--CLI MODE-->
% <--SEQUENTIAL TEST REQUIRED-->
skip_if_no_native_unittest_runner();
%=============================================================================
moduleRoot = modulepath('tests_manager');
savedPath = path();
savedWorkers = maxNumCompThreads(1);
savedNative = getenv('NELSON_UNITTEST_FORCE_NATIVE_RUNNER');
setenv('NELSON_UNITTEST_FORCE_NATIVE_RUNNER', 'TRUE');
addpath(fullfile(moduleRoot, 'functions'));
addpath(fullfile(moduleRoot, 'functions', '+nelson', '+unittest', 'private'));
fixture = fullfile(tempdir(), ['directory_target_', createGUID()]);
mkdir(fixture);
cleanup = onCleanup(@() cleanupDirectoryTarget(fixture, savedPath, savedWorkers, savedNative));

filewrite(fullfile(fixture, 'test_dir_target.m'), 'asserts.istrue(true);');
filewrite(fullfile(fixture, 'bug_dir_target.m'), 'asserts.istrue(true);');
filewrite(fullfile(fixture, 'bench_dir_target.m'), 'asserts.istrue(true);');

% getDirectoriesToTest resolves a directory, normalized with a trailing '/'.
expectedDir = [fullpath(fixture), '/'];
asserts.isequal(getDirectoriesToTest(fixture), {expectedDir});
asserts.isequal(getDirectoriesToTest({fixture}), {expectedDir});

% A module name or a file is not treated as a directory target.
asserts.istrue(isempty(getDirectoriesToTest('tests_manager')));
asserts.istrue(isempty(getDirectoriesToTest(fullfile(fixture, 'test_dir_target.m'))));
asserts.istrue(isempty(getDirectoriesToTest(['missing_', createGUID()])));

% Default option 'all_tests' runs test_*.m and bug_*.m, not bench_*.m.
defaultXml = fullfile(fixture, 'default.xml');
output = evalc('status = test_run(fixture, defaultXml);');
asserts.istrue(status);
assertReportCount(defaultXml, 2);

% 'all' adds bench_*.m.
allXml = fullfile(fixture, 'all.xml');
output = evalc('status = test_run(fixture, ''all'', allXml);');
asserts.istrue(status);
assertReportCount(allXml, 3);

% 'benchs' runs only bench_*.m.
benchXml = fullfile(fixture, 'bench.xml');
output = evalc('status = test_run(fixture, ''benchs'', benchXml);');
asserts.istrue(status);
assertReportCount(benchXml, 1);

% A cell of directories is accepted.
cellXml = fullfile(fixture, 'cell.xml');
output = evalc('status = test_run({fixture}, ''all_tests'', cellXml);');
asserts.istrue(status);
assertReportCount(cellXml, 2);

% A failing file is reported as an error.
filewrite(fullfile(fixture, 'bug_dir_target.m'), 'asserts.istrue(false);');
failureXml = fullfile(fixture, 'failure.xml');
output = evalc('status = test_run(fixture, failureXml);');
asserts.isfalse(status);
assertReportCount(failureXml, 2);
asserts.istrue(contains(fileread(failureXml), '<error type="error"'));
%=============================================================================
function assertReportCount(filename, count)
  % Count the executed cases from the <testcase> entries. The <testsuites>
  % 'tests' attribute is not used here because it excludes benches.
  xml = fileread(filename);
  asserts.isequal(numel(regexp(xml, '<testcase ', 'match')), count);
end
%=============================================================================
function cleanupDirectoryTarget(fixture, savedPath, savedWorkers, savedNative)
  path(savedPath);
  maxNumCompThreads(savedWorkers);
  setenv('NELSON_UNITTEST_FORCE_NATIVE_RUNNER', savedNative);
  if isdir(fixture)
    rmdir(fixture, 's');
  end
end
%=============================================================================
