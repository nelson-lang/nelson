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
% Breakpoints follow the edited lines, are invalid until saved, then reach the evaluator.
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
fixture = fullfile(fixtureDirectory, 'editor_edit_fun.m');
filewrite(fixture, ['function r = editor_edit_fun(x)', LF, ...
  '  r = x + 1;', LF, ...
  '  r = r * 2;', LF, ...
  'end', LF]);
addpath(fixtureDirectory);
pathCleanup = onCleanup(@() rmpath(fixtureDirectory)); %#ok<NLS0004>
editorCleanup = onCleanup(@() nelson.gui.internal.editor('close')); %#ok<NLS0004>
dbclear all
nelson.gui.internal.editor('open', fixture);
nelson.gui.internal.editor('toggleBreakpoint', 3);
b = dbstatus();
asserts.isequal(b.line, 3);
%=============================================================================
% inserting a line above moves the marker and makes it invalid until saved
nelson.gui.internal.editor('insertLine', 2, '  disp(x);');
e = nelson.gui.internal.editor('breakpoints');
asserts.isequal(e.line, 4);
asserts.istrue(e.invalid);
% the evaluator still has the breakpoint of the saved file
b = dbstatus();
asserts.isequal(b.line, 3);
%=============================================================================
% a marker added while editing waits for the save
nelson.gui.internal.editor('toggleBreakpoint', 2);
e = nelson.gui.internal.editor('breakpoints');
asserts.isequal([e.line], [2 4]);
asserts.istrue(all([e.invalid]));
b = dbstatus();
asserts.isequal(b.line, 3);
%=============================================================================
% saving pushes the moved and the new marker to the evaluator
asserts.istrue(nelson.gui.internal.editor('save'));
e = nelson.gui.internal.editor('breakpoints');
asserts.isequal([e.line], [2 4]);
asserts.isfalse(any([e.invalid]));
b = dbstatus();
asserts.isequal(b.line, [2 4]);
content = fileread(fixture);
asserts.istrue(contains(content, 'disp(x);'));
dbclear all
% release the cleanups here, not at process exit, where the editor is already shutting down
clear editorCleanup
clear pathCleanup
clear fixtureDirectoryCleanup
%=============================================================================
