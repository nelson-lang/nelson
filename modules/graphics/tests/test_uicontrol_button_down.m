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
% ButtonDownFcn of a uicontrol runs on a right press, and on a left press while
% Enable is 'off' or 'inactive'. A left press on an enabled control is a click:
% it runs Callback, not ButtonDownFcn.
press = '{"buttonDown":true}';
f = figure('Visible', 'off');
u = uicontrol(f, 'Style', 'pushbutton', 'String', 'go', 'Position', [10 10 80 30]);
u.ButtonDownFcn = @(src, evt) set(src, 'UserData', [src.UserData, {evt}]);
u.UserData = {};
% left press on an enabled control
assert_isfalse(nelson.graphics.internal.webUicontrolAction(u, 1, press));
drawnow();
assert_istrue(isempty(u.UserData));
% right press
assert_istrue(nelson.graphics.internal.webUicontrolAction(u, 3, press));
drawnow();
assert_isequal(numel(u.UserData), 1);
assert_isequal(u.UserData{1}.EventName, 'ButtonDown');
assert_isequal(u.UserData{1}.Source, u);
assert_isequal(f.SelectionType, 'alt');
assert_isequal(f.CurrentObject, u);
% left press while Enable is off, then inactive
for state = {'off', 'inactive'}
  u.UserData = {};
  u.Enable = state{1};
  assert_istrue(nelson.graphics.internal.webUicontrolAction(u, 1, press));
  drawnow();
  assert_isequal(numel(u.UserData), 1);
  assert_isequal(f.SelectionType, 'normal');
end
% no ButtonDownFcn: nothing runs
u.ButtonDownFcn = [];
assert_isfalse(nelson.graphics.internal.webUicontrolAction(u, 3, press));
close(f);
%=============================================================================
