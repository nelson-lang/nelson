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
% uitoolbar, uipushtool and uitoggletool: defaults of the reference, parents,
% callbacks and the toolbar description sent to the figure page
f = figure('Visible', 'off');
tb = uitoolbar(f);
assert_isequal(tb.Type, 'uitoolbar');
assert_isequal(tb.Parent, f);
assert_isapprox(tb.BackgroundColor, [0.9608 0.9608 0.9608], 1e-4);
assert_isequal(char(tb.Visible), 'on');
%=============================================================================
pt = uipushtool(tb, 'Tooltip', 'x');
tt = uitoggletool(tb);
assert_isequal(pt.Type, 'uipushtool');
assert_isequal(pt.Tooltip, 'x');
assert_isequal(pt.Parent, tb);
assert_isequal(pt.CData, []);
assert_isequal(pt.Icon, '');
assert_isequal(char(pt.Enable), 'on');
assert_isequal(char(pt.Separator), 'off');
assert_isequal(tt.Type, 'uitoggletool');
assert_isequal(char(tt.State), 'off');
assert_isfalse(isprop(pt, 'State'));
% newest child first
assert_isequal(numel(tb.Children), 2);
assert_isequal(tb.Children(1), tt);
assert_isequal(tb.Children(2), pt);
%=============================================================================
assert_checkerror('uipushtool(f);', 'Toolbar parent expected for a tool.', 'Nelson:uitoolbar:invalidToolParent');
uf = uifigure('Visible', 'off');
tb2 = uitoolbar(uf);
assert_isequal(tb2.Parent, uf);
delete(uf);
%=============================================================================
% State from code runs OnCallback / OffCallback only
tb.UserData = {};
tt.OnCallback = @(src, event) set(tb, 'UserData', [get(tb, 'UserData'), {'on'}]);
tt.OffCallback = @(src, event) set(tb, 'UserData', [get(tb, 'UserData'), {'off'}]);
tt.ClickedCallback = @(src, event) set(tb, 'UserData', [get(tb, 'UserData'), {'clicked'}]);
tt.State = 'on';
drawnow();
tt.State = 'off';
drawnow();
assert_isequal(tb.UserData, {'on', 'off'});
% a click flips State, then runs OnCallback and ClickedCallback
tb.UserData = {};
nelson.graphics.internal.webUicontrolAction(tt, 0, '');
drawnow();
assert_isequal(char(tt.State), 'on');
assert_isequal(tb.UserData, {'on', 'clicked'});
%=============================================================================
pt.UserData = 0;
pt.ClickedCallback = @(src, event) set(src, 'UserData', get(src, 'UserData') + 1);
nelson.graphics.internal.webUicontrolAction(pt, 0, '');
drawnow();
assert_isequal(pt.UserData, 1);
pt.Enable = 'off';
nelson.graphics.internal.webUicontrolAction(pt, 0, '');
drawnow();
assert_isequal(pt.UserData, 1);
%=============================================================================
% the figure page gets one row per toolbar, tools left to right
pt.CData = rand(16, 16, 3);
pt.Separator = 'on';
frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isequal(numel(frame.toolbars), 1);
tools = frame.toolbars(1).tools;
if ~iscell(tools)
  tools = num2cell(tools);
end
assert_isequal(numel(tools), 2);
assert_isfalse(tools{1}.toggle);
assert_istrue(tools{1}.separator);
assert_isequal(tools{1}.icon.width, 16);
assert_istrue(tools{2}.toggle);
assert_istrue(tools{2}.state);
tt.Visible = 'off';
frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isequal(numel(frame.toolbars(1).tools), 1);
delete(f);
%=============================================================================
