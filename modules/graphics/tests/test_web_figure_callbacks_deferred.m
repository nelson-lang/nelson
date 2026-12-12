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
% The web figure hosts deliver browser input as commands drained between the
% statements of a running script (nelson.graphics.internal.webFigureKeyEvent,
% nelson.graphics.internal.figureMouseEvent 'web', nelson.graphics.internal.webUicontrolAction). Those commands only
% queue the figure callbacks: they run at the next drawnow()/pause(), as native
% window events do, never in the middle of the statement that delivered them.
% So the classic frame loop below (read UserData, work, write it back) cannot
% overwrite a key release delivered in between -- the write-back happens
% before the callbacks run, and the release wins.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 320 240]);
f.WindowKeyPressFcn = @(source, event) recordTurnKey(source, event, true);
f.WindowKeyReleaseFcn = @(source, event) recordTurnKey(source, event, false);
f.UserData = struct('turnRight', false, 'frame', 0);
%=============================================================================
% frame body: read, input arrives (press then release), write back
state = get(f, 'UserData');
assert_istrue(nelson.graphics.internal.webFigureKeyEvent(f, true, '', 'rightarrow', false, false, false, false));
assert_istrue(nelson.graphics.internal.webFigureKeyEvent(f, false, '', 'rightarrow', false, false, false, false));
live = get(f, 'UserData');
assert_isfalse(live.turnRight);
state.frame = 1;
set(f, 'UserData', state);
% the frame pacing runs both queued callbacks, in order
pause(0.1);
live = get(f, 'UserData');
assert_isfalse(live.turnRight);
assert_isequal(live.frame, 1);
%=============================================================================
% a press alone survives the same write-back: the callbacks did run
state = get(f, 'UserData');
assert_istrue(nelson.graphics.internal.webFigureKeyEvent(f, true, '', 'rightarrow', false, false, false, false));
state.frame = 2;
set(f, 'UserData', state);
drawnow();
live = get(f, 'UserData');
assert_istrue(live.turnRight);
assert_isequal(live.frame, 2);
%=============================================================================
% nelson.graphics.internal.webFlushCallbacks runs the queued callbacks now and returns how many:
% the web hosts append it to a figure action evaluated while idle (direct RPC)
assert_istrue(nelson.graphics.internal.webFigureKeyEvent(f, false, '', 'rightarrow', false, false, false, false));
assert_istrue(nelson.graphics.internal.webFigureKeyEvent(f, true, '', 'rightarrow', false, false, false, false));
assert_istrue(nelson.graphics.internal.webFigureKeyEvent(f, false, '', 'rightarrow', false, false, false, false));
live = get(f, 'UserData');
assert_istrue(live.turnRight);
assert_isequal(nelson.graphics.internal.webFlushCallbacks(), 3);
live = get(f, 'UserData');
assert_isfalse(live.turnRight);
assert_isequal(nelson.graphics.internal.webFlushCallbacks(), 0);
%=============================================================================
% mouse events through the web entry point queue their callbacks the same way
f.WindowButtonDownFcn = @(source, event) set(source, 'UserData', 'pressed');
f.UserData = 'idle';
assert_istrue(nelson.graphics.internal.figureMouseEvent(f, 'press', [160 120], 'web'));
assert_isequal(f.UserData, 'idle');
drawnow();
assert_isequal(f.UserData, 'pressed');
%=============================================================================
% so does a uicontrol action
button = uicontrol('Parent', f, 'Style', 'pushbutton', 'String', 'Apply', ...
  'Callback', @(source, event) set(f, 'UserData', 'applied'));
drawnow();
assert_istrue(nelson.graphics.internal.webUicontrolAction(button, 0, ''));
assert_isequal(f.UserData, 'pressed');
drawnow();
assert_isequal(f.UserData, 'applied');
close(f);
%=============================================================================
function recordTurnKey(figureHandle, event, pressed)
  state = get(figureHandle, 'UserData');
  if strcmp(event.Key, 'rightarrow')
    state.turnRight = pressed;
  end
  set(figureHandle, 'UserData', state);
end
%=============================================================================
