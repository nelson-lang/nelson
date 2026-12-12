%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--GUI MODE-->
% <--ENGLISH IMPOSED-->
%=============================================================================
% dbstop if caught error seen from the editor: raising line shown, dbcont resumes in the catch.
% The editor-driven checks need the headless nelson.gui.internal.editor hook; the desktop
% serves the editor through Monaco and provides no such hook, so skip then.
editorHookAvailable = true;
try
  nelson.gui.internal.editor('close');
catch editorHookProbe
  editorHookAvailable = ~strcmp(editorHookProbe.identifier, 'Nelson:editor:hookUnavailable');
end
skip_testsuite(~editorHookAvailable, 'the headless text editor hook is unavailable (editor served by the desktop)');
LF = char(10);
fixtureDirectory = tempname();
mkdir(fixtureDirectory);
fixtureDirectoryCleanup = onCleanup(@() rmdir(fixtureDirectory, 's')); %#ok<NLS0004>
fixture = fullfile(fixtureDirectory, 'editor_err_fun.m');
filewrite(fixture, ['function r = editor_err_fun(x)', LF, ...
  '  r = x + 1;', LF, ...
  '  r = undefined_editor_thing + r;', LF, ...
  'end', LF]);
addpath(fixtureDirectory);
pathCleanup = onCleanup(@() rmpath(fixtureDirectory)); %#ok<NLS0004>
editorCleanup = onCleanup(@() nelson.gui.internal.editor('close')); %#ok<NLS0004>
global editor_test_log
editor_test_log = {};
dbclear all
nelson.gui.internal.editor('open', fixture);
dbstop if caught error
nelson.gui.internal.editor('queueCommand', ...
  'global editor_test_log; editor_test_log{end+1} = nelson.gui.internal.editor(''debugState'');');
nelson.gui.internal.editor('queueCommand', ...
  'global editor_test_log; editor_test_log{end+1} = nelson.gui.internal.editor(''hover'', 2, 3);');
nelson.gui.internal.editor('queueCommand', 'nelson.gui.internal.editor(''command'', ''continue'');');
caught = '';
try
  editor_err_fun(1);
catch e
  caught = e.message;
end
% clear before asserting: a failed assert caught by the runner would pause here forever
dbclear all
asserts.istrue(contains(caught, 'undefined_editor_thing'));
asserts.isequal(numel(editor_test_log), 2);
state = editor_test_log{1};
asserts.istrue(state.paused);
asserts.isequal(state.reason, 'error');
asserts.isequal(state.line, 3);
asserts.istrue(strcmp(strrep(state.file, '\', '/'), strrep(fixture, '\', '/')));
asserts.istrue(contains(state.errorMessage, 'undefined_editor_thing'));
asserts.isequal(editor_test_log{2}, 'r = 2');
clear global editor_test_log
% release the cleanups here, not at process exit, where the editor is already shutting down
clear editorCleanup
clear pathCleanup
clear fixtureDirectoryCleanup
%=============================================================================
