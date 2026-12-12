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
% Gutter breakpoints: line adjustment, conditions, enable/disable, dbstop/dbclear follow-up.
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
fixture = fullfile(fixtureDirectory, 'editor_bp_fun.m');
filewrite(fixture, ['function r = editor_bp_fun(x)', LF, ...
  '  % comment', LF, ...
  '  r = x + 1;', LF, ...
  '  for k = 1:2', LF, ...
  '    r = r + k;', LF, ...
  '  end', LF, ...
  'end', LF]);
addpath(fixtureDirectory);
pathCleanup = onCleanup(@() rmpath(fixtureDirectory)); %#ok<NLS0004>
editorCleanup = onCleanup(@() nelson.gui.internal.editor('close')); %#ok<NLS0004>
dbclear all
nelson.gui.internal.editor('open', fixture);
asserts.istrue(strcmp(nelson.gui.internal.editor('currentFile'), fixture));
%=============================================================================
% a click on a comment line moves to the next executable line
nelson.gui.internal.editor('toggleBreakpoint', 2);
b = dbstatus();
asserts.isequal(b.name, 'editor_bp_fun');
asserts.isequal(b.line, 3);
e = nelson.gui.internal.editor('breakpoints');
asserts.isequal(e.line, 3);
asserts.istrue(e.enabled);
asserts.isfalse(e.invalid);
asserts.isequal(e.condition, '');
%=============================================================================
% toggling the marker again removes it
nelson.gui.internal.editor('toggleBreakpoint', 3);
asserts.istrue(isempty(dbstatus()));
asserts.istrue(isempty(nelson.gui.internal.editor('breakpoints')));
%=============================================================================
% the `end` of the loop is a breakpoint line of its own
nelson.gui.internal.editor('toggleBreakpoint', 6);
b = dbstatus();
asserts.isequal(b.line, 6);
nelson.gui.internal.editor('toggleBreakpoint', 6);
%=============================================================================
% conditions set from the editor
nelson.gui.internal.editor('toggleBreakpoint', 5);
r = nelson.gui.internal.editor('setCondition', 5, 'k == 2');
asserts.istrue(r);
b = dbstatus();
asserts.isequal(b.line, 5);
asserts.isequal(b.expression, {'k == 2'});
[r, msg] = nelson.gui.internal.editor('setCondition', 5, 'k >>> 2');
asserts.isfalse(r);
asserts.isequal(msg, _('The condition ''k >>> 2'' contains a syntax error.'));
b = dbstatus();
asserts.isequal(b.expression, {'k == 2'});
e = nelson.gui.internal.editor('breakpoints');
asserts.isequal(e.condition, 'k == 2');
%=============================================================================
% disabled breakpoints stay listed but are not armed
asserts.istrue(nelson.gui.internal.editor('setEnabled', 5, false));
e = nelson.gui.internal.editor('breakpoints');
asserts.isfalse(e.enabled);
b = dbstatus();
asserts.isequal(b.line, 5);
asserts.istrue(nelson.gui.internal.editor('setEnabled', 5, true));
e = nelson.gui.internal.editor('breakpoints');
asserts.istrue(e.enabled);
%=============================================================================
% the gutter follows the console
dbstop in editor_bp_fun at 3
nelson.gui.internal.editor('debugState');
e = nelson.gui.internal.editor('breakpoints');
asserts.isequal([e.line], [3 5]);
dbclear all
nelson.gui.internal.editor('debugState');
asserts.istrue(isempty(nelson.gui.internal.editor('breakpoints')));
% release the cleanups here, not at process exit, where the editor is already shutting down
clear editorCleanup
clear pathCleanup
clear fixtureDirectoryCleanup
%=============================================================================
