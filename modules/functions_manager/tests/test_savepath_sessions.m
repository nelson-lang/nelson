%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 8-->
%=============================================================================
% Folders saved by one session are found again by the next one. The preference
% folder and userpath are redirected to a temporary folder in every process.
nelson_cli = [modulepath('nelson', 'bin'), '/nelson-cli'];
cli_available = isfile(nelson_cli) || (ispc() && isfile([nelson_cli, '.exe']));
skip_testsuite(~cli_available, ['Executable not found: ', nelson_cli]);
%=============================================================================
root = [tempdir(), 'test_savepath_sessions_', createGUID()];
accent = char([233, 116, 233]);
first = [root, '/it''s ', accent];
last = [root, '/at the end'];
user = [root, '/user'];
preferences = [root, '/preferences'];
cellfun(@mkdir, {root, first, last, user, preferences});
cleanup_root = onCleanup(@() rmdir(root, 's'));
previous_preferences = getenv('NELSON_PREFERENCES_PATH');
previous_userpath = getenv('NELSON_USERPATH');
cleanup_preferences = onCleanup(@() setenv('NELSON_PREFERENCES_PATH', previous_preferences));
cleanup_userpath = onCleanup(@() setenv('NELSON_USERPATH', previous_userpath));
setenv('NELSON_PREFERENCES_PATH', preferences);
setenv('NELSON_USERPATH', user);
% no user module: they are loaded from an empty folder
previous_modules = getenv('NELSON_EXTERNAL_MODULES_PATH');
cleanup_modules = onCleanup(@() setenv('NELSON_EXTERNAL_MODULES_PATH', previous_modules));
setenv('NELSON_EXTERNAL_MODULES_PATH', [user, '/']);
filewrite([first, '/saved_first_function.m'], ['function r = saved_first_function()', newline, 'r = 11;', newline, 'end', newline]);
filewrite([last, '/saved_last_function.m'], ['function r = saved_last_function()', newline, 'r = 22;', newline, 'end', newline]);
saved_file = [preferences, '/searchpath.conf'];
%=============================================================================
% first session
save_script = [root, '/save_session.m'];
filewrite(save_script, [ ...
  'assert(startsWith(prefdir(), ''', quoted(root), '''));', newline, ...
  'addpath(''', quoted(first), ''');', newline, ...
  'addpath(''', quoted(last), ''', ''-end'');', newline, ...
  'fprintf(''[status %d]'', savepath());', newline]);
output = run_session(nelson_cli, save_script, '');
asserts.istrue(contains(output, '[status 0]'), output);
asserts.istrue(isfile(saved_file));
data = jsondecode(fileread(saved_file));
asserts.isequal(numel(cellstr(data.first)), 1);
asserts.isequal(numel(cellstr(data.last)), 1);
%=============================================================================
% next session: folders at the same place, available in startup.m
filewrite([user, '/startup.m'], ['fprintf(''[startup %d]'', saved_first_function());', newline]);
check_script = [root, '/check_session.m'];
filewrite(check_script, [ ...
  'p = strsplit(path(), pathsep());', newline, ...
  'fprintf(''[%d %d]'', saved_first_function(), saved_last_function());', newline, ...
  'fprintf(''[begin %d]'', endsWith(p{2}, char([32, 233, 116, 233])));', newline, ...
  'fprintf(''[end %d]'', endsWith(p{end}, ''at the end''));', newline, ...
  'fprintf(''[same %d]'', strcmp(pathdef(), path()));', newline]);
output = run_session(nelson_cli, check_script, '');
expected = {'[startup 11]', '[11 22]', '[begin 1]', '[end 1]', '[same 1]'};
for k = 1:numel(expected)
  asserts.istrue(contains(output, expected{k}), output);
end
%=============================================================================
% the option that disables the user startup also ignores the saved path
exist_script = [root, '/exist_session.m'];
filewrite(exist_script, ['fprintf(''[exist %d]'', exist(''saved_last_function''));', newline]);
output = run_session(nelson_cli, exist_script, ' --no-user-startup');
asserts.istrue(contains(output, '[exist 0]'), output);
%=============================================================================
% a missing folder and a damaged file do not stop the startup
delete([user, '/startup.m']);
rmdir(first, 's');
output = run_session(nelson_cli, exist_script, '');
asserts.istrue(contains(output, '[exist 2]'), output);
asserts.istrue(contains(output, 'not found'), output);
filewrite(saved_file, '{"first": [');
output = run_session(nelson_cli, exist_script, '');
asserts.istrue(contains(output, '[exist 0]'), output);
asserts.istrue(contains(output, 'searchpath.conf'), output);
%=============================================================================
function text = quoted(text)
  text = replace(text, '''', '''''');
end
%=============================================================================
function output = run_session(nelson_cli, script, options)
  command = ['"', nelson_cli, '" --quiet --no-ipc --language en_US', options, ' --file "', script, '"'];
  [status, output] = system(command, 60);
  asserts.isequal(status, 0, output);
end
%=============================================================================
