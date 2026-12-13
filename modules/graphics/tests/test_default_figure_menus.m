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
f = figure('Visible', 'off');
tops = {'figMenuFile', 'figMenuEdit', 'figMenuView', 'figMenuInsert', 'figMenuTools', 'figMenuHelp'};
for k = 1:numel(tops)
  m = findall(f, 'Tag', tops{k});
  assert_isequal(numel(m), 1);
  assert_isequal(m.Type, 'uimenu');
  assert_isequal(char(m.HandleVisibility), 'off');
  assert_isequal(m.Parent, f);
  assert_isequal(m.Position, k);
end
% hidden from findobj and Children, the items under them too
assert_istrue(isempty(findobj(f, 'Type', 'uimenu')));
assert_istrue(isempty(f.Children));
% all children: the most recent first, as their Position
assert_isequal(get(allchild(f), 'Tag')', fliplr(tops));
% a menu of the user comes after them
m = uimenu(f, 'Text', 'Run');
assert_isequal(m.Position, 7);
assert_isequal(allchild(f)(1), m);
delete(m);
file = findall(f, 'Tag', 'figMenuFile');
assert_isequal(file.Text, '&File');
open = findall(f, 'Tag', 'figMenuOpen');
assert_isequal(open.Accelerator, 'O');
assert_isequal(open.Parent, file);
assert_isequal(char(findall(f, 'Tag', 'figMenuFileSave').Separator), 'on');
%=============================================================================
% the items of each menu, in the order of the reference
expected = struct();
expected.figMenuFile = {'figMenuNewFigure', 'figMenuOpen', 'figMenuFileClose', 'figMenuFileSave', ...
  'figMenuFileSaveAs', 'figMenuFileExportPng', 'printMenu'};
expected.figMenuEdit = {'figMenuEditUndo', 'figMenuEditRedo', 'figMenuEditCut', 'figMenuEditCopy', ...
  'figMenuEditPaste', 'figMenuEditDelete', 'figMenuEditSelectAll', 'figMenuEditCopyFigure', ...
  'figMenuEditGCF', 'figMenuEditGCA', 'figMenuEditGCO'};
expected.figMenuView = {'figMenuFigureToolbar', 'figMenuCameraToolbar', 'figMenuPlotDetails', ...
  'figMenuPropertyInspector'};
expected.figMenuInsert = {'figMenuInsertXLabel', 'figMenuInsertYLabel', 'figMenuInsertZLabel', ...
  'figMenuInsertTitle', 'figMenuInsertLegend', 'figMenuInsertColorbar', 'figMenuInsertLine', ...
  'figMenuInsertArrow', 'figMenuInsertTextArrow', 'figMenuInsertArrow2', 'figMenuInsertTextbox', ...
  'figMenuInsertRectangle', 'figMenuInsertEllipse', 'figMenuInsertLight'};
expected.figMenuTools = {'figMenuToolsPlotedit', 'figLinked', 'figDataManagerBrushTools', ...
  'figMenuZoomIn', 'figMenuZoomOut', 'figMenuPan', 'figMenuRotate3D', 'figMenuDatatip', ...
  'figMenuResetView', 'figMenuFit'};
expected.figMenuHelp = {'figMenuHelpGraphics', 'figMenuHelpAnnotatingGraphs', ...
  'figMenuHelpPrintingExport'};
count = numel(tops);
for k = 1:numel(tops)
  listed = fliplr(get(allchild(findall(f, 'Tag', tops{k})), 'Tag')');
  assert_isequal(listed, expected.(tops{k}));
  count = count + numel(listed);
end
everyMenu = findall(f, 'Type', 'uimenu');
assert_isequal(numel(everyMenu), count);
% Ctrl+key accelerators, as the reference gives them
accelerators = {'figMenuOpen', 'O'; 'figMenuFileClose', 'W'; 'figMenuFileSave', 'S'; ...
  'printMenu', 'P'; 'figMenuEditUndo', 'Z'; 'figMenuEditRedo', 'Y'; 'figMenuEditCut', 'X'; ...
  'figMenuEditCopy', 'C'; 'figMenuEditPaste', 'V'; 'figMenuEditSelectAll', 'A'};
for k = 1:size(accelerators, 1)
  assert_isequal(findall(f, 'Tag', accelerators{k, 1}).Accelerator, accelerators{k, 2});
end
assert_isequal(sum(arrayfun(@(m) ~isempty(m.Accelerator), everyMenu)), size(accelerators, 1));
% a line above the first item of each group
separated = {'figMenuFileSave', 'figMenuFileExportPng', 'figMenuEditCut', 'figMenuEditSelectAll', ...
  'figMenuEditCopyFigure', 'figMenuEditGCF', 'figMenuPropertyInspector', 'figMenuInsertLegend', ...
  'figMenuInsertLine', 'figMenuInsertLight', 'figMenuZoomIn', 'figMenuResetView', ...
  'figMenuHelpAnnotatingGraphs'};
for k = 1:numel(separated)
  assert_isequal(char(findall(f, 'Tag', separated{k}).Separator), 'on');
end
assert_isequal(sum(arrayfun(@(m) strcmp(char(m.Separator), 'on'), everyMenu)), numel(separated));
assert_isequal(findall(f, 'Tag', 'figMenuEditCut').Text, 'Cu&t');
assert_isequal(findall(f, 'Tag', 'figMenuInsertZLabel').Text, '&Z Label');
assert_isequal(findall(f, 'Tag', 'figMenuInsertLight').Text, 'L&ight');
%=============================================================================
% MenuBar 'none' and uifigure have none; MenuBar back to 'figure' brings them back
g = figure('Visible', 'off', 'MenuBar', 'none');
assert_istrue(isempty(findall(g, 'Type', 'uimenu')));
g.MenuBar = 'figure';
assert_isequal(numel(findall(g, 'Tag', 'figMenuTools')), 1);
g.MenuBar = 'none';
assert_istrue(isempty(findall(g, 'Type', 'uimenu')));
u = uifigure('Visible', 'off');
assert_istrue(isempty(findall(u, 'Type', 'uimenu')));
delete(u);
%=============================================================================
% clf keeps them; a saved figure reopens with one set of them
plot(axes(f), 1:3);
clf(f);
assert_isequal(numel(findall(f, 'Tag', 'figMenuFile')), 1);
figfile = [tempname(), '.fig'];
savefig(f, figfile);
h = openfig(figfile, 'invisible');
assert_isequal(numel(findall(h, 'Tag', 'figMenuFile')), 1);
close(h);
delete(figfile);
%=============================================================================
% the items the engine runs
toolbarItem = findall(f, 'Tag', 'figMenuFigureToolbar');
feval(toolbarItem.MenuSelectedFcn, toolbarItem, []);
assert_isequal(char(f.ToolBar), 'none');
assert_isequal(char(toolbarItem.Checked), 'off');
feval(toolbarItem.MenuSelectedFcn, toolbarItem, []);
assert_isequal(char(f.ToolBar), 'figure');
assert_isequal(char(toolbarItem.Checked), 'on');
before = numel(findall(groot, 'Type', 'figure'));
newItem = findall(f, 'Tag', 'figMenuNewFigure');
feval(newItem.MenuSelectedFcn, newItem, []);
assert_isequal(numel(findall(groot, 'Type', 'figure')), before + 1);
close(gcf);
% the items the window runs have no MenuSelectedFcn
windowItems = {'figMenuFileSaveAs', 'figMenuEditCut', 'figMenuEditCopy', 'figMenuEditPaste', ...
  'figMenuEditDelete', 'figMenuEditSelectAll', 'figMenuInsertZLabel', 'figMenuInsertLight'};
for k = 1:numel(windowItems)
  assert_istrue(isempty(findall(f, 'Tag', windowItems{k}).MenuSelectedFcn));
end
%=============================================================================
% the figure window shows them without a menu of the user, as the uimenu objects are
w = figure('Visible', 'off');
list = jsondecode(nelson.graphics.internal.webDisplayList(w));
assert_istrue(list.defaultMenus);
assert_isfalse(isfield(list, 'menus'));
assert_isequal(numel(list.defaultMenuTree), 6);
viewMenu = findall(w, 'Tag', 'figMenuView');
viewMenu.Text = 'Display';
list = jsondecode(nelson.graphics.internal.webDisplayList(w));
assert_isequal(list.defaultMenuTree(3).text, 'Display');
set(findall(w, 'Tag', 'figMenuInsert'), 'Visible', 'off');
list = jsondecode(nelson.graphics.internal.webDisplayList(w));
assert_isequal(numel(list.defaultMenuTree), 5);
delete(findall(w, 'Tag', 'figMenuHelp'));
list = jsondecode(nelson.graphics.internal.webDisplayList(w));
assert_isequal(numel(list.defaultMenuTree), 4);
userMenu = uimenu(w, 'Text', 'Run');
list = jsondecode(nelson.graphics.internal.webDisplayList(w));
assert_isequal(list.menus.text, 'Run');
delete(userMenu);
list = jsondecode(nelson.graphics.internal.webDisplayList(w));
assert_isfalse(isfield(list, 'menus'));
% MenuBar 'none' takes them away, 'figure' brings the six back
w.MenuBar = 'none';
list = jsondecode(nelson.graphics.internal.webDisplayList(w));
assert_isfalse(isfield(list, 'defaultMenus'));
w.MenuBar = 'figure';
list = jsondecode(nelson.graphics.internal.webDisplayList(w));
assert_isequal(numel(list.defaultMenuTree), 6);
% a uifigure has no menu bar
u = uifigure('Visible', 'off');
list = jsondecode(nelson.graphics.internal.webDisplayList(u));
assert_isfalse(isfield(list, 'defaultMenus'));
delete(u);
%=============================================================================
% the window gets the accelerator of an item, and the one the user gives or takes away
a = figure('Visible', 'off');
set(findall(a, 'Tag', 'figMenuFileSaveAs'), 'Accelerator', 'E');
set(findall(a, 'Tag', 'printMenu'), 'Accelerator', '');
list = jsondecode(nelson.graphics.internal.webDisplayList(a));
items = list.defaultMenuTree(1).children;
if ~iscell(items)
  items = num2cell(items);
end
keys = struct();
for k = 1:numel(items)
  if isfield(items{k}, 'accelerator')
    keys.(items{k}.tag) = items{k}.accelerator;
  end
end
assert_isequal(keys, struct('figMenuOpen', 'O', 'figMenuFileClose', 'W', 'figMenuFileSave', 'S', ...
  'figMenuFileSaveAs', 'E'));
% the window knows a figure without axes: its Insert menu offers no label there
assert_isfalse(list.hasAxes);
axes(a);
list = jsondecode(nelson.graphics.internal.webDisplayList(a));
assert_istrue(list.hasAxes);
%=============================================================================
close all force
