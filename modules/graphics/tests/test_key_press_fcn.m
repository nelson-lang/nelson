%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A key typed in a figure runs its WindowKeyPressFcn, then its KeyPressFcn; a release
% runs WindowKeyReleaseFcn, then KeyReleaseFcn. A key typed in a uicontrol runs the
% KeyPressFcn and KeyReleaseFcn of the control.
%=============================================================================
function test_key_press_fcn()
  global KEY_LOG
  KEY_LOG = {};
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  f.WindowKeyPressFcn = @(src, evt) log_key('window press', evt);
  f.KeyPressFcn = @(src, evt) log_key('press', evt);
  f.WindowKeyReleaseFcn = @(src, evt) log_key('window release', evt);
  f.KeyReleaseFcn = @(src, evt) log_key('release', evt);
  assert_istrue(nelson.graphics.internal.webFigureKeyEvent(f, true, 'a', 'a', false, false, false, false));
  drain_callbacks();
  assert_istrue(nelson.graphics.internal.webFigureKeyEvent(f, false, 'a', 'a', false, false, false, false));
  drain_callbacks();
  assert_isequal(KEY_LOG, {'window press:a:a', 'press:a:a', 'window release:a:a', 'release:a:a'});
  %---------------------------------------------------------------------------
  % KeyPressFcn alone
  KEY_LOG = {};
  f.WindowKeyPressFcn = [];
  assert_istrue(nelson.graphics.internal.webFigureKeyEvent(f, true, 'b', 'b', true, false, false, false));
  drain_callbacks();
  assert_isequal(KEY_LOG, {'press:b:b'});
  %---------------------------------------------------------------------------
  % no callback: nothing delivered
  f.KeyPressFcn = [];
  assert_isfalse(nelson.graphics.internal.webFigureKeyEvent(f, true, 'c', 'c', false, false, false, false));
  close(f);
  %---------------------------------------------------------------------------
  KEY_LOG = {};
  f = figure('Visible', 'off');
  s = uicontrol(f, 'Style', 'slider', 'Position', [10 10 150 20]);
  s.KeyPressFcn = @(src, evt) log_key('press', evt);
  s.KeyReleaseFcn = @(src, evt) log_key('release', evt);
  nelson.graphics.internal.uicontrolKeyEvent(s, 'up');
  drain_callbacks();
  assert_isequal(KEY_LOG, {'press::uparrow', 'release::uparrow'});
  KEY_LOG = {};
  nelson.graphics.internal.uicontrolKeyEvent(s, 'space');
  drain_callbacks();
  assert_isequal(KEY_LOG, {'press: :space', 'release: :space'});
  %---------------------------------------------------------------------------
  % an 'inactive' control ignores the keyboard
  KEY_LOG = {};
  s.Enable = 'inactive';
  nelson.graphics.internal.uicontrolKeyEvent(s, 'up');
  drain_callbacks();
  assert_isequal(KEY_LOG, {});
  close(f);
  %---------------------------------------------------------------------------
  % a focused uitable takes the keys: WindowKeyPressFcn of the figure, then its own
  % KeyPressFcn; the KeyPressFcn of the figure does not run
  KEY_LOG = {};
  f = uifigure('Visible', 'off');
  f.WindowKeyPressFcn = @(src, evt) log_key('window press', evt);
  f.KeyPressFcn = @(src, evt) log_key('figure press', evt);
  t = uitable(f, 'Data', magic(3));
  t.KeyPressFcn = @(src, evt) log_key('table press', evt);
  t.KeyReleaseFcn = @(src, evt) log_key('table release', evt);
  assert_istrue(nelson.graphics.internal.webFigureKeyEvent(t, true, 'x', 'x', false, false, false, false));
  drain_callbacks();
  assert_istrue(nelson.graphics.internal.webFigureKeyEvent(t, false, 'x', 'x', false, false, false, false));
  drain_callbacks();
  assert_isequal(KEY_LOG, {'window press:x:x', 'table press:x:x', 'table release:x:x'});
  % a focused uicontrol too, unless it is inactive
  KEY_LOG = {};
  b = uicontrol(f, 'Style', 'pushbutton');
  b.KeyPressFcn = @(src, evt) log_key('button press', evt);
  f.WindowKeyPressFcn = [];
  assert_istrue(nelson.graphics.internal.webFigureKeyEvent(b, true, 'y', 'y', false, false, false, false));
  drain_callbacks();
  assert_isequal(KEY_LOG, {'button press:y:y'});
  b.Enable = 'inactive';
  assert_isfalse(nelson.graphics.internal.webFigureKeyEvent(b, true, 'y', 'y', false, false, false, false));
  close(f);
  clear global KEY_LOG
end
%=============================================================================
function log_key(kind, evt)
  global KEY_LOG
  KEY_LOG{end + 1} = [kind, ':', evt.Character, ':', evt.Key];
end
%=============================================================================
function drain_callbacks()
  for k = 1:6
    drawnow();
  end
end
%=============================================================================
