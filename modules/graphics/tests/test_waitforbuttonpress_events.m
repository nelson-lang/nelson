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
% waitforbuttonpress returns 0 on a mouse press and 1 on a key press in the
% current figure, and fails when the figure is closed. The presses come from
% timers, which run while it waits.
f = figure('Visible', 'off');
plot(1:10);
t = timer('StartDelay', 0.2, 'TimerFcn', @(~, ~) nelson.graphics.internal.figureMouseEvent(f, 'press', [100 100], ...
  'web'));
start(t);
assert_isequal(waitforbuttonpress(), 0);
delete(t);
t = timer('StartDelay', 0.2, 'TimerFcn', ...
  @(~, ~) nelson.graphics.internal.webFigureKeyEvent(f, true, 'a', 'a', false, false, false, false));
start(t);
assert_isequal(waitforbuttonpress(), 1);
delete(t);
% a press made before the wait does not end it
nelson.graphics.internal.figureMouseEvent(f, 'press', [100 100], 'web');
t = timer('StartDelay', 0.2, 'TimerFcn', ...
  @(~, ~) nelson.graphics.internal.webFigureKeyEvent(f, true, 'b', 'b', false, false, false, false));
start(t);
assert_isequal(waitforbuttonpress(), 1);
delete(t);
t = timer('StartDelay', 0.2, 'TimerFcn', @(~, ~) close(f));
start(t);
assert_checkerror('waitforbuttonpress()', _('waitforbuttonpress exit because figure has been deleted.'));
delete(t);
%=============================================================================
