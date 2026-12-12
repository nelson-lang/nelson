%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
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
% opentoline places the cursor of the editor at a line, and at a column when given.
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
fixture = fullfile(fixtureDirectory, 'opentoline_fixture.m');
filewrite(fixture, ['function r = opentoline_fixture(x)', LF, '  r = x + 1;', LF, '  r = r * 2;', LF, 'end', LF]);
editorCleanup = onCleanup(@() nelson.gui.internal.editor('close')); %#ok<NLS0004>
opentoline(fixture, 2);
asserts.istrue(strcmp(strrep(nelson.gui.internal.editor('currentFile'), '\', '/'), strrep(fixture, '\', '/')));
asserts.isequal(nelson.gui.internal.editor('cursor'), [2 1]);
opentoline(fixture, 3, 7);
asserts.isequal(nelson.gui.internal.editor('cursor'), [3 7]);
% a column past the end of the line stops at the end of the line
opentoline(fixture, 2, 200);
asserts.isequal(nelson.gui.internal.editor('cursor'), [2 13]);
% the arguments are checked before the editor is touched
assert_checkerror('opentoline(fixture)', _('Wrong number of input arguments.'));
assert_checkerror('opentoline(3, 2)', _('A file name is expected as first argument.'));
assert_checkerror('opentoline(fixture, 0)', _('A line number of 1 or more is expected as second argument.'));
assert_checkerror('opentoline(fixture, 2, 0)', _('A column number of 1 or more is expected as third argument.'));
% release the cleanups here, not at process exit, where the editor is already shutting down
clear editorCleanup
clear fixtureDirectoryCleanup
%=============================================================================
