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
% A figure without its toolbar flags the web display list, so the figure panel hides
% its navigation tools and details bar. The axes stay navigable with the mouse and
% the keyboard.
f = figure('Visible', 'off');
ax = axes('Parent', f);
plot(ax, 1:5);
drawnow();
frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isfalse(isfield(frame, 'toolbarHidden'));

f.ToolBar = 'none';
drawnow();
frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_istrue(frame.toolbarHidden);
assert_isequal(numel(frame.rotatableAxes), 1);

f.ToolBar = 'auto';
drawnow();
frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isfalse(isfield(frame, 'toolbarHidden'));
%=============================================================================
% ToolBar 'auto' follows MenuBar: the toolbar shows only beside the menu bar
toolbarHidden = @(h) isfield(jsondecode(nelson.graphics.internal.webDisplayList(h)), 'toolbarHidden');
menuBarShown = @(h) isfield(jsondecode(nelson.graphics.internal.webDisplayList(h)), 'defaultMenus');
f.MenuBar = 'none';
drawnow();
assert_isequal(char(f.ToolBar), 'auto');
assert_istrue(toolbarHidden(f));
assert_isfalse(menuBarShown(f));
% ToolBar 'figure' shows the toolbar alone
f.ToolBar = 'figure';
drawnow();
assert_isfalse(toolbarHidden(f));
assert_isfalse(menuBarShown(f));
% ToolBar 'none' leaves the menu bar alone
f.MenuBar = 'figure';
f.ToolBar = 'none';
drawnow();
assert_istrue(toolbarHidden(f));
assert_istrue(menuBarShown(f));
f.ToolBar = 'auto';
drawnow();
assert_isfalse(toolbarHidden(f));
assert_istrue(menuBarShown(f));
close(f);
%=============================================================================
% the same from the creation of the figure
f = figure('Visible', 'off', 'MenuBar', 'none');
assert_istrue(toolbarHidden(f));
close(f);
f = figure('Visible', 'off', 'MenuBar', 'none', 'ToolBar', 'figure');
assert_isfalse(toolbarHidden(f));
close(f);
% a uifigure has neither bar
f = uifigure('Visible', 'off');
assert_istrue(toolbarHidden(f));
assert_isfalse(menuBarShown(f));
close(f);
%=============================================================================
