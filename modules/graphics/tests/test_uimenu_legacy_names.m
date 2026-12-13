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
%=============================================================================
% Label and Callback stand for Text and MenuSelectedFcn
m = uimenu(f, 'Label', 'Hello', 'Callback', @(src, event) set(src, 'UserData', 1));
asserts.isequal(m.Text, 'Hello');
asserts.isequal(m.Label, 'Hello');
asserts.isequal(class(m.MenuSelectedFcn), 'function_handle');
asserts.isequal(class(m.Callback), 'function_handle');
m.Text = 'X';
asserts.isequal(m.Label, 'X');
set(m, 'Label', 'Y');
asserts.isequal(get(m, 'Text'), 'Y');
% hidden
asserts.isfalse(any(strcmp(properties(m), 'Label')));
asserts.isfalse(any(strcmp(properties(m), 'Callback')));
asserts.isfalse(isfield(get(m), 'Label'));
%=============================================================================
% UIContextMenu stands for ContextMenu on every object that has one
ax = axes(f);
l = line(ax, 1:3, 1:3);
c = uicontextmenu(f);
l.UIContextMenu = c;
asserts.isequal(l.ContextMenu, c);
asserts.isequal(l.UIContextMenu, c);
asserts.isequal(get(ax, 'UIContextMenu'), get(ax, 'ContextMenu'));
asserts.isfalse(any(strcmp(properties(l), 'UIContextMenu')));
% Callback of a context menu stands for ContextMenuOpeningFcn
c.Callback = @(src, event) disp('open');
asserts.isequal(class(c.ContextMenuOpeningFcn), 'function_handle');
%=============================================================================
% Accelerator: one character or nothing
m.Accelerator = 'k';
asserts.isequal(m.Accelerator, 'k');
asserts.isequal(get(m, 'Accelerator'), 'k');
id = '';
try
  m.Accelerator = 'ab';
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:expectedCharacter');
%=============================================================================
% the menu bar reaches the figure window with the accelerators, the hidden menus left out,
% and the default menus of MenuBar 'figure'
sub = uimenu(m, 'Text', 'Go', 'Accelerator', 'g');
uimenu(m, 'Text', 'Hidden', 'Visible', 'off');
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
menus = list.menus;
asserts.isequal(menus.text, 'Y');
asserts.isequal(menus.accelerator, 'k');
asserts.isequal(numel(menus.children), 1);
asserts.isequal(menus.children.text, 'Go');
asserts.isequal(menus.children.accelerator, 'g');
asserts.istrue(list.defaultMenus);
f.MenuBar = 'none';
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
asserts.isfalse(isfield(list, 'defaultMenus'));
asserts.isequal(list.menus.text, 'Y');
% a figure without menus of the user has the default menus alone
f2 = figure('Visible', 'off');
list = jsondecode(nelson.graphics.internal.webDisplayList(f2));
asserts.isfalse(isfield(list, 'menus'));
asserts.istrue(list.defaultMenus);
tops = list.defaultMenuTree;
asserts.isequal({tops.tag}, ...
  {'figMenuFile', 'figMenuEdit', 'figMenuView', 'figMenuInsert', 'figMenuTools', 'figMenuHelp'});
% MenuBar 'none' without menus of the user: no menu bar
f2.MenuBar = 'none';
list = jsondecode(nelson.graphics.internal.webDisplayList(f2));
asserts.isfalse(isfield(list, 'menus'));
asserts.isfalse(isfield(list, 'defaultMenus'));
close all
%=============================================================================
