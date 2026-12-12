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
close all
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:10);
%=============================================================================
% the toolbar an axes starts with takes no button
id = '';
try
  axtoolbarbtn(ax.Toolbar);
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:defaultAxesToolbar');
%=============================================================================
tb = axtoolbar(ax);
asserts.istrue(isempty(tb.Children));
p = axtoolbarbtn(tb);
asserts.isequal(p.Type, 'toolbarpushbutton');
asserts.isequal(class(p), 'nelson.ui.controls.ToolbarPushButton');
asserts.isequal(p.Icon, 'none');
asserts.isequal(p.Tooltip, '');
asserts.isequal(p.Parent, tb);
asserts.isequal(tb.Children, p);
asserts.isfalse(isprop(p, 'Value'));
s = axtoolbarbtn(tb, 'state', 'Tooltip', 'Hi', 'Tag', 'mine');
asserts.isequal(s.Type, 'toolbarstatebutton');
asserts.isequal(class(s), 'nelson.ui.controls.ToolbarStateButton');
asserts.isequal(char(s.Value), 'off');
asserts.isequal(tb.Children, [s; p]);
s.Value = 1;
asserts.isequal(char(s.Value), 'on');
s.Value = 'off';
asserts.isequal(char(s.Value), 'off');
asserts.isfalse(isprop(s, 'ButtonPushedFcn'));
%=============================================================================
% icons
s.Icon = 'zoomin';
asserts.isequal(s.Icon, 'zoomin');
s.Icon = rand(16, 16, 3);
asserts.isequal(size(s.Icon), [16 16 3]);
s.Icon = ones(4) * 64;
s.Icon = uint8(zeros(4));
id = '';
try
  s.Icon = ones(4) * 65;
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:invalidIndexedIcon');
id = '';
try
  s.Icon = 'no_such_icon_file.png';
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:iconFileNotFound');
icon = [tempdir(), 'axtoolbarbtn_icon.png'];
imwrite(uint8(255 * rand(16, 16, 3)), icon);
s.Icon = icon;
asserts.isequal(s.Icon, icon);
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
asserts.istrue(startsWith(list.rotatableAxes.toolbar{1}.iconUrl, 'data:image/png;base64,'));
s.Icon = rand(16, 16, 3);
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
asserts.isequal(list.rotatableAxes.toolbar{1}.icon.width, 16);
delete(icon);
%=============================================================================
% wrong styles and parents
id = '';
try
  axtoolbarbtn(tb, 'toggle');
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:invalidToolbarButtonStyle');
id = '';
try
  axtoolbarbtn(ax);
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:axesToolbarParent');
% a wrong property leaves no button behind
n = numel(tb.Children);
try
  axtoolbarbtn(tb, 'push', 'Icon', ones(3) * 100);
catch
end
asserts.isequal(numel(tb.Children), n);
%=============================================================================
% a click runs the callback with its event data
s.Icon = 'none';
s.ValueChangedFcn = @(src, event) set(src, 'UserData', event);
nelson.graphics.internal.webUicontrolAction(s, 1);
drawnow();
b2bEvent = s.UserData;
asserts.isequal(b2bEvent.EventName, 'ValueChanged');
asserts.isequal(b2bEvent.Source, s);
asserts.isequal(b2bEvent.Axes, ax);
asserts.istrue(b2bEvent.Value);
asserts.isfalse(b2bEvent.PreviousValue);
asserts.isequal(char(s.Value), 'on');
p.ButtonPushedFcn = @(src, event) set(src, 'UserData', event);
nelson.graphics.internal.webUicontrolAction(p, 1);
drawnow();
b2bPushed = p.UserData;
asserts.isequal(b2bPushed.EventName, 'ButtonPushed');
asserts.isequal(b2bPushed.Axes, ax);
%=============================================================================
% the display names a button by its tooltip
R = evalc('disp(s)');
asserts.istrue(contains(R, 'ToolbarStateButton (Hi) with properties:'));
asserts.istrue(contains(R, 'ValueChangedFcn'));
R = evalc('disp(p)');
asserts.istrue(contains(R, 'ToolbarPushButton with properties:'));
asserts.istrue(contains(R, 'ButtonPushedFcn'));
R = evalc('disp(tb)');
asserts.istrue(contains(R, 'AxesToolbar with properties:'));
asserts.istrue(contains(R, 'SelectionChangedFcn'));
%=============================================================================
% a deleted button leaves the toolbar
delete(p);
asserts.isequal(tb.Children, s);
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
asserts.isequal(numel(list.rotatableAxes.toolbar), 1);
s.Visible = 'off';
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
asserts.istrue(isempty(list.rotatableAxes.toolbar));
close(f);
%=============================================================================
