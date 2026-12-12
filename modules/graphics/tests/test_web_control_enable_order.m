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
% The engine checks Enable and Editable again when the page sends an action, and gives the
% controls in their tab order: the first created first, the inside of a container after it.
close all
f = figure('Visible', 'off');
a = uicontrol(f, 'Style', 'edit', 'String', 'A');
p = uipanel(f);
b = uicontrol(p, 'Style', 'edit', 'String', 'B');
c = uicontrol(f, 'Style', 'pushbutton', 'String', 'C', 'Callback', @(src, event) set(src, 'UserData', 1));
%=============================================================================
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
controls = list.controls;
if ~iscell(controls)
  controls = num2cell(controls);
end
texts = cellfun(@(x) x.text, controls, 'UniformOutput', false);
texts = texts(~cellfun(@isempty, texts));
asserts.isequal(texts(:)', {'A', 'B', 'C'});
% a new order of the children is a new tab order
f.Children = f.Children([end, 1:end-1]);
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
controls = list.controls;
if ~iscell(controls)
  controls = num2cell(controls);
end
texts = cellfun(@(x) x.text, controls, 'UniformOutput', false);
texts = texts(~cellfun(@isempty, texts));
asserts.isequal(texts(:)', {'B', 'C', 'A'});
%=============================================================================
% a control turned off after the page drew it takes no action
c.Enable = 'off';
asserts.isfalse(nelson.graphics.internal.webUicontrolAction(c, 1, ''));
drawnow();
asserts.istrue(isempty(c.UserData));
c.Enable = 'inactive';
asserts.isfalse(nelson.graphics.internal.webUicontrolAction(c, 1, ''));
drawnow();
asserts.istrue(isempty(c.UserData));
% a press still reaches ButtonDownFcn
c.ButtonDownFcn = @(src, event) set(src, 'Tag', 'pressed');
nelson.graphics.internal.webUicontrolAction(c, 1, '{"buttonDown":true}');
drawnow();
asserts.isequal(c.Tag, 'pressed');
c.Enable = 'on';
asserts.istrue(nelson.graphics.internal.webUicontrolAction(c, 1, ''));
drawnow();
asserts.isequal(c.UserData, 1);
a.Enable = 'off';
asserts.isfalse(nelson.graphics.internal.webUicontrolAction(a, 0, 'typed'));
asserts.isequal(a.String, 'A');
close all
%=============================================================================
uf = uifigure('Visible', 'off');
ef = uieditfield(uf, 'Value', 'x', 'ValueChangedFcn', @(src, event) set(src, 'UserData', 1));
ef.Enable = 'off';
asserts.isfalse(nelson.graphics.internal.webUicontrolAction(ef, 0, 'typed'));
asserts.isequal(ef.Value, 'x');
ef.Enable = 'on';
% Editable 'off': shown as read only, a value typed is refused
ef.Editable = 'off';
asserts.isfalse(nelson.graphics.internal.webUicontrolAction(ef, 0, 'typed'));
asserts.isfalse(nelson.graphics.internal.webUicontrolAction(ef, 0, '{"changing":"t"}'));
asserts.isequal(ef.Value, 'x');
list = jsondecode(nelson.graphics.internal.webDisplayList(uf));
asserts.istrue(list.controls.readOnly);
ef.Editable = 'on';
asserts.istrue(nelson.graphics.internal.webUicontrolAction(ef, 0, 'typed'));
drawnow();
asserts.isequal(ef.Value, 'typed');
asserts.isequal(ef.UserData, 1);
list = jsondecode(nelson.graphics.internal.webDisplayList(uf));
asserts.isfalse(isfield(list.controls, 'readOnly'));
%=============================================================================
s = uislider(uf, 'Enable', 'off');
asserts.isfalse(nelson.graphics.internal.webUicontrolAction(s, 40, ''));
asserts.isequal(s.Value, 0);
close all
%=============================================================================
