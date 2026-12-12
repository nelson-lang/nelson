%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% CurrentKey and CurrentModifier: hidden, read-only, set by each key pressed in
% the figure.
f = figure('Visible', 'off');
assert_isequal(f.CurrentKey, '0');
assert_isequal(f.CurrentModifier, cell(1, 0));
s = get(f);
assert_isfalse(isfield(s, 'CurrentKey'));
assert_isfalse(isfield(s, 'CurrentModifier'));
assert_istrue(isprop(f, 'CurrentKey'));
assert_istrue(isprop(f, 'CurrentModifier'));
%=============================================================================
% the key and the modifiers held, with or without a callback
nelson.graphics.internal.webFigureKeyEvent(f, true, 'A', 'a', true, true, false, false);
assert_isequal(f.CurrentKey, 'a');
assert_isequal(f.CurrentModifier, {'shift', 'control'});
assert_isequal(f.CurrentCharacter, 'A');
% a named key: no character, CurrentCharacter keeps the last one
nelson.graphics.internal.webFigureKeyEvent(f, true, '', 'leftarrow', false, false, false, false);
assert_isequal(f.CurrentKey, 'leftarrow');
assert_isequal(f.CurrentModifier, cell(1, 0));
assert_isequal(f.CurrentCharacter, 'A');
% a release leaves them
nelson.graphics.internal.webFigureKeyEvent(f, false, '', 'escape', false, false, true, false);
assert_isequal(f.CurrentKey, 'leftarrow');
% the system key is 'command'
nelson.graphics.internal.webFigureKeyEvent(f, true, '', 'windows', false, false, false, true);
assert_isequal(f.CurrentModifier, {'command'});
%=============================================================================
% the Modifier field of the event is a row
f.KeyPressFcn = @(src, evt) set(src, 'UserData', evt);
nelson.graphics.internal.webFigureKeyEvent(f, true, '!', '1', true, false, true, false);
drawnow();
assert_isequal(f.UserData.Key, '1');
assert_isequal(f.UserData.Character, '!');
assert_isequal(f.UserData.Modifier, {'shift', 'alt'});
nelson.graphics.internal.webFigureKeyEvent(f, true, 'q', 'q', false, false, false, false);
drawnow();
assert_isequal(size(f.UserData.Modifier), [1 0]);
%=============================================================================
% read-only
msg = [sprintf(_('Got error for property: %s'), 'CurrentKey'), newline, ...
  sprintf(_('Property is read-only: %s'), 'CurrentKey')];
assert_checkerror('f.CurrentKey = ''b'';', msg);
msg = [sprintf(_('Got error for property: %s'), 'CurrentModifier'), newline, ...
  sprintf(_('Property is read-only: %s'), 'CurrentModifier')];
assert_checkerror('set(f, ''CurrentModifier'', {''shift''})', msg);
close(f);
%=============================================================================
