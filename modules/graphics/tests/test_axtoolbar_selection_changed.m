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
% SelectionChangedFcn of an axes toolbar: a click on one of its buttons
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:3);
[tb, btns] = axtoolbar(ax, {'export', 'zoomin', 'pan'});
tb.SelectionChangedFcn = @(src, event) set(src, 'UserData', [src.UserData, {event}]);
tb.UserData = {};
% a mode button the window runs: only the selection reaches the engine
nelson.graphics.internal.webUicontrolAction(btns(1), 1, '{"selection":true}');
drawnow();
event = tb.UserData{1};
assert_isequal(event.EventName, 'SelectionChanged');
assert_isequal(event.Source, tb);
assert_isequal(event.Axes, ax);
assert_isequal(event.Selection, btns(1));
assert_istrue(isempty(event.PreviousSelection));
assert_isequal(char(btns(1).Value), 'off');
% a button with a callback of the user: its callback, then the selection
btns(2).ValueChangedFcn = @(src, event) set(src, 'UserData', event.Value);
nelson.graphics.internal.webUicontrolAction(btns(2), 1);
drawnow();
assert_istrue(btns(2).UserData);
event = tb.UserData{2};
assert_isequal(event.Selection, btns(2));
assert_isequal(event.PreviousSelection, btns(1));
% the export dropdown
nelson.graphics.internal.webUicontrolAction(btns(3), 1, '{"selection":true}');
drawnow();
event = tb.UserData{3};
assert_isequal(event.Selection, btns(3));
assert_isequal(event.PreviousSelection, btns(2));
% a push button of the user
p = axtoolbarbtn(tb, 'push');
nelson.graphics.internal.webUicontrolAction(p, 1);
drawnow();
assert_isequal(tb.UserData{4}.Selection, p);
assert_isequal(numel(tb.UserData), 4);
% a new toolbar starts without selection
tb2 = axtoolbar(ax, {'pan'});
tb2.SelectionChangedFcn = @(src, event) set(src, 'UserData', event);
nelson.graphics.internal.webUicontrolAction(tb2.Children(1), 1, '{"selection":true}');
drawnow();
assert_istrue(isempty(tb2.UserData.PreviousSelection));
close(f);
%=============================================================================
