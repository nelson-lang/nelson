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
% A debug session seen from the editor; the K>> commands are queued before the call.
%=============================================================================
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
fixture = fullfile(fixtureDirectory, 'editor_dbg_fun.m');
filewrite(fixture, ['function r = editor_dbg_fun(x)', LF, ...
  '  s.a = x * 2;', LF, ...
  '  r = s.a + 1;', LF, ...
  '  r = r * 2;', LF, ...
  'end', LF]);
addpath(fixtureDirectory);
pathCleanup = onCleanup(@() rmpath(fixtureDirectory)); %#ok<NLS0004>
editorCleanup = onCleanup(@() nelson.gui.internal.editor('close')); %#ok<NLS0004>
global editor_test_log
editor_test_log = {};
dbclear all
nelson.gui.internal.editor('open', fixture);
nelson.gui.internal.editor('toggleBreakpoint', 3);
b = dbstatus();
asserts.isequal(b.line, 3);
%=============================================================================
% paused on line 3: state, data tips for a variable, a field and a selection
nelson.gui.internal.editor('queueCommand', ...
  'global editor_test_log; editor_test_log{end+1} = nelson.gui.internal.editor(''debugState'');');
nelson.gui.internal.editor('queueCommand', ...
  'global editor_test_log; editor_test_log{end+1} = nelson.gui.internal.editor(''hover'', 2, 3);');
nelson.gui.internal.editor('queueCommand', ...
  'global editor_test_log; editor_test_log{end+1} = nelson.gui.internal.editor(''hover'', 3, 9);');
nelson.gui.internal.editor('queueCommand', ...
  'global editor_test_log; editor_test_log{end+1} = nelson.gui.internal.editor(''hover'', 2, 10);');
nelson.gui.internal.editor('queueCommand', 'nelson.gui.internal.editor(''command'', ''step'');');
nelson.gui.internal.editor('queueCommand', ...
  'global editor_test_log; editor_test_log{end+1} = nelson.gui.internal.editor(''debugState'');');
nelson.gui.internal.editor('queueCommand', 'nelson.gui.internal.editor(''command'', ''continue'');');
y = editor_dbg_fun(5);
asserts.isequal(y, 22);
asserts.isequal(numel(editor_test_log), 5);
state = editor_test_log{1};
asserts.istrue(state.paused);
asserts.istrue(strcmp(strrep(state.file, '\', '/'), strrep(fixture, '\', '/')));
asserts.isequal(state.line, 3);
asserts.isequal(state.reason, 'breakpoint');
asserts.istrue(state.canStep);
asserts.isequal(state.executionLine, 3);
% `s` on line 2, column 3
asserts.istrue(startsWith(editor_test_log{2}, 's = 1'));
asserts.istrue(endsWith(editor_test_log{2}, 'struct (a)'));
% `s.a` on line 3, column 9
asserts.isequal(editor_test_log{3}, 's.a = 10');
% `x` on line 2, column 10
asserts.isequal(editor_test_log{4}, 'x = 5');
state = editor_test_log{5};
asserts.istrue(state.paused);
asserts.isequal(state.line, 4);
asserts.isequal(state.reason, 'step');
%=============================================================================
% after the run the editor shows nothing paused
state = nelson.gui.internal.editor('debugState');
asserts.isfalse(state.paused);
asserts.isequal(state.executionLine, -1);
dbclear all
clear global editor_test_log
% release the cleanups here, not at process exit, where the editor is already shutting down
clear editorCleanup
clear pathCleanup
clear fixtureDirectoryCleanup
%=============================================================================
