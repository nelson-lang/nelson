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
ax = axes(f);
p = plot(ax, 1:10);
lg = legend(ax, 'a');
cm = lg.ContextMenu;
assert_istrue(isgraphics(cm, 'uicontextmenu'));
assert_isequal(cm.Tag, 'defaultlegendcontextmenu');
assert_isequal(char(cm.HandleVisibility), 'off');
assert_isequal(char(cm.Visible), 'off');
assert_istrue(isempty(cm.Parent));
items = flipud(allchild(cm));
assert_isequal(numel(items), 11);
assert_isequal(items(1).Text, 'Delete');
assert_isequal(items(end).Tag, 'scribe:legend:propedit');
assert_isequal(char(items(2).Separator), 'on');
assert_isequal(numel(allchild(findobj(cm, 'Tag', 'scribe:legend:linewidth'))), 13);
assert_isequal(lg.ContextMenu, cm);
%=============================================================================
% the items act on the legend the menu opens on, and mark its values
run_item = @(menu, tag) feval(findall(menu, 'Tag', tag).MenuSelectedFcn, findall(menu, 'Tag', tag), []);
run_item(cm, 'scribe:legend:location:southwest');
assert_isequal(lg.Location, 'southwest');
run_item(cm, 'scribe:legend:linewidth:3.0');
assert_isequal(lg.LineWidth, 3);
run_item(cm, 'scribe:legend:interpreter:none');
assert_isequal(lg.Interpreter, 'none');
run_item(cm, 'scribe:legend:orientation:horizontal');
assert_isequal(lg.Orientation, 'horizontal');
run_item(cm, 'scribe:legend:numcolumns:2');
assert_isequal(lg.NumColumns, 2);
run_item(cm, 'scribe:legend:numcolumns:auto');
assert_isequal(char(lg.NumColumnsMode), 'auto');
nelson.graphics.internal.defaultContextMenuAction(cm, 'open', lg);
assert_isequal(char(findall(cm, 'Tag', 'scribe:legend:location:southwest').Checked), 'on');
assert_isequal(char(findall(cm, 'Tag', 'scribe:legend:location:northeast').Checked), 'off');
assert_isequal(char(findall(cm, 'Tag', 'scribe:legend:linewidth:3.0').Checked), 'on');
assert_isequal(char(findall(cm, 'Tag', 'scribe:legend:interpreter:none').Checked), 'on');
assert_isequal(char(findall(cm, 'Tag', 'scribe:legend:numcolumns:auto').Checked), 'on');
%=============================================================================
cb = colorbar(ax);
cbm = cb.ContextMenu;
assert_isequal(cbm.Tag, 'defaultContextMenu');
assert_isequal(numel(allchild(cbm)), 6);
assert_isequal(char(findall(cbm, 'Tag', 'scribe:colorbar:colormap:parula').Checked), 'on');
run_item(cbm, 'scribe:colorbar:location:westoutside');
assert_isequal(cb.Location, 'westoutside');
run_item(cbm, 'scribe:colorbar:colormap:hot');
assert_isequal(colormap(ax), hot(size(colormap(ax), 1)));
nelson.graphics.internal.defaultContextMenuAction(cbm, 'open', cb);
assert_isequal(char(findall(cbm, 'Tag', 'scribe:colorbar:colormap:hot').Checked), 'on');
assert_isequal(char(findall(cbm, 'Tag', 'scribe:colorbar:colormap:parula').Checked), 'off');
assert_isfalse(isequal(lg.ContextMenu, cbm));
%=============================================================================
% data tips share one menu held by their figure, hidden from findobj
dt1 = datatip(p, 3, 3);
dt2 = datatip(p, 5, 5);
dm = dt1.ContextMenu;
assert_isequal(dm.Tag, 'DataCursorModeContextMenu');
assert_isequal(dm.Parent, f);
assert_isequal(dt2.ContextMenu, dm);
assert_isequal(numel(findall(f, 'Type', 'uicontextmenu')), 1);
assert_istrue(isempty(findobj(f, 'Type', 'uicontextmenu')));
run_item(dm, 'DataCursorSnapDataVertex');
assert_isequal(char(datacursormode(f).SnapToDataVertex), 'on');
run_item(dm, 'DataCursorMousePosition');
assert_isequal(char(datacursormode(f).SnapToDataVertex), 'off');
nelson.graphics.internal.defaultContextMenuAction(dm, 'open', dt1);
assert_isequal(char(findall(dm, 'Tag', 'DataCursorMousePosition').Checked), 'on');
run_item(dm, 'DataCursorDeleteDatatip');
assert_isfalse(isgraphics(dt1));
assert_istrue(isgraphics(dt2));
run_item(dm, 'DataCursorDeleteAll');
assert_isfalse(isgraphics(dt2));
%=============================================================================
% Delete takes the object and its menu away
run_item(cm, 'scribe:legend:delete');
assert_isfalse(isgraphics(lg));
assert_isfalse(isgraphics(cm));
run_item(cbm, 'scribe:colorbar:delete');
assert_isfalse(isgraphics(cb));
%=============================================================================
% a value set before the first read replaces the default menu
lg2 = legend(ax, 'b');
lg2.ContextMenu = [];
assert_istrue(isempty(lg2.ContextMenu));
own = uicontextmenu(f);
lg2.ContextMenu = own;
assert_isequal(lg2.ContextMenu, own);
close(f);
