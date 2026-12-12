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
assert_istrue(isempty(findall(f, 'Tag', 'figMenuFileSaveAs').MenuSelectedFcn));
%=============================================================================
close all force
