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
% ValueChangingFcn runs with the live value the page sends while the user drags or
% types; Value changes only when the value is settled.
close all
f = uifigure('Visible', 'off');
%=============================================================================
s = uislider(f, 'Value', 10);
s.ValueChangingFcn = @(src, event) set(src, 'UserData', event);
asserts.istrue(nelson.graphics.internal.webUicontrolAction(s, 30, '{"changing":30}'));
drawnow();
event = s.UserData;
asserts.isequal(event.Value, 30);
asserts.isequal(event.EventName, 'ValueChanging');
asserts.isequal(event.Source, s);
asserts.isequal(s.Value, 10);
% the value settled runs ValueChangedFcn and sets Value
s.ValueChangedFcn = @(src, event) set(src, 'Tag', sprintf('%g>%g', event.PreviousValue, event.Value));
asserts.istrue(nelson.graphics.internal.webUicontrolAction(s, 35, ''));
drawnow();
asserts.isequal(s.Value, 35);
asserts.isequal(s.Tag, '10>35');
%=============================================================================
k = uiknob(f, 'ValueChangingFcn', @(src, event) set(src, 'UserData', event.Value));
nelson.graphics.internal.webUicontrolAction(k, 42.5, '{"changing":42.5}');
drawnow();
asserts.isequal(k.UserData, 42.5);
asserts.isequal(k.Value, 0);
%=============================================================================
sp = uispinner(f, 'Value', 2, 'ValueChangingFcn', @(src, event) set(src, 'UserData', event.Value));
nelson.graphics.internal.webUicontrolAction(sp, 0, '{"changing":5}');
drawnow();
asserts.isequal(sp.UserData, 5);
asserts.isequal(sp.Value, 2);
%=============================================================================
ef = uieditfield(f, 'Value', 'a', 'ValueChangingFcn', @(src, event) set(src, 'UserData', event.Value));
nelson.graphics.internal.webUicontrolAction(ef, 0, '{"changing":"abc"}');
drawnow();
asserts.isequal(ef.UserData, 'abc');
asserts.isequal(ef.Value, 'a');
%=============================================================================
ta = uitextarea(f, 'ValueChangingFcn', @(src, event) set(src, 'UserData', event.Value));
% the page escapes the line breaks
nelson.graphics.internal.webUicontrolAction(ta, 0, '{"changing":"one\ntwo"}');
drawnow();
asserts.isequal(ta.UserData, {'one'; 'two'});
%=============================================================================
rs = uislider(f, 'range', 'ValueChangingFcn', @(src, event) set(src, 'UserData', event.Value));
nelson.graphics.internal.webUicontrolAction(rs, 0, '{"changing":[20,60]}');
drawnow();
asserts.isequal(rs.UserData, [20 60]);
%=============================================================================
% a live value the engine cannot read is refused
asserts.isfalse(nelson.graphics.internal.webUicontrolAction(s, 0, '{"changing":{}}'));
asserts.isfalse(nelson.graphics.internal.webUicontrolAction(s, 0, '{"changing":'));
%=============================================================================
% the page is told which controls want the live value
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
controls = list.controls;
if ~iscell(controls)
  controls = num2cell(controls);
end
handles = cellfun(@(c) c.handle, controls);
flags = cellfun(@(c) isfield(c, 'changing') && c.changing, controls);
asserts.istrue(flags(handles == nelson.graphics.internal.webGraphicsHandle(s, 'number')));
s.ValueChangingFcn = '';
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
controls = list.controls;
if ~iscell(controls)
  controls = num2cell(controls);
end
handles = cellfun(@(c) c.handle, controls);
flags = cellfun(@(c) isfield(c, 'changing') && c.changing, controls);
asserts.isfalse(flags(handles == nelson.graphics.internal.webGraphicsHandle(s, 'number')));
close all
%=============================================================================
