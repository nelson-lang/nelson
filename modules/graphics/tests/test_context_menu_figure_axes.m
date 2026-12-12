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
% A right click on the figure canvas opens the context menu of the axes under
% the pointer, else the figure one; its ContextMenuOpeningFcn gets that object.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f, 'Position', [0.5 0.1 0.4 0.8]);
plot(ax, 1:3);
s = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isfalse(isfield(s, 'contextMenuHandle'));
assert_isfalse(isfield(s, 'axesContextMenus'));
%=============================================================================
cm = uicontextmenu(f);
uimenu(cm, 'Text', 'Axes item');
ax.ContextMenu = cm;
cm.ContextMenuOpeningFcn = @(src, evt) set(src, 'UserData', evt.ContextObject);
cf = uicontextmenu(f);
f.ContextMenu = cf;
cf.ContextMenuOpeningFcn = @(src, evt) set(src, 'UserData', evt.ContextObject);
s = jsondecode(nelson.graphics.internal.webDisplayList(f));
% a figure menu without items is still sent: its opening runs the callback
assert_isequal(s.contextMenuHandle, nelson.graphics.internal.webGraphicsHandle(cf, 'number'));
assert_isfalse(isfield(s, 'contextMenu'));
assert_isequal(numel(s.axesContextMenus), 1);
assert_isequal(s.axesContextMenus(1).handle, nelson.graphics.internal.webGraphicsHandle(ax, 'number'));
assert_isequal(s.axesContextMenus(1).contextMenuHandle, nelson.graphics.internal.webGraphicsHandle(cm, 'number'));
assert_isapprox(s.axesContextMenus(1).rect(:)', [0.5 0.1 0.4 0.8], 1e-6);
assert_isequal(s.axesContextMenus(1).contextMenu(1).text, 'Axes item');
%=============================================================================
nelson.graphics.internal.webUicontrolAction(cm, 1, num2str(nelson.graphics.internal.webGraphicsHandle(ax, 'number')));
drawnow();
assert_isequal(cm.UserData, ax);
nelson.graphics.internal.webUicontrolAction(cf, 1, num2str(nelson.graphics.internal.webGraphicsHandle(f, 'number')));
drawnow();
assert_isequal(cf.UserData, f);
%=============================================================================
% the axes of a hidden tab take no right click
delete(ax);
tg = uitabgroup(f);
t1 = uitab(tg);
t2 = uitab(tg);
ax2 = axes(t2);
ax2.ContextMenu = cm;
s = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isfalse(isfield(s, 'axesContextMenus'));
tg.SelectedTab = t2;
s = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isequal(s.axesContextMenus(1).handle, nelson.graphics.internal.webGraphicsHandle(ax2, 'number'));
delete(f);
%=============================================================================
