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
% The context menus: the editing menu of the plot edit mode for each type of
% object, its entries as undo steps, and the ContextMenu of any graphics object.
%=============================================================================
function test_plotedit_context_menu()
  checkMenusByType();
  checkPropertyEntries();
  checkColorFontText();
  checkLegendClearColormap();
  checkObjectContextMenus();
end
%=============================================================================
function r = menuAt(f, x, y)
  r = jsondecode(nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, 'number'), ...
    jsonencode(struct('action', 'editmenu', 'x', x, 'y', y))));
end
%=============================================================================
function texts = entries(r)
  texts = cellfun(@(item) item.text, r.items, 'UniformOutput', false)';
end
%=============================================================================
function op = findOp(r, predicate)
  k = find(cellfun(predicate, r.ops), 1);
  assert_isfalse(isempty(k));
  op = r.ops{k};
end
%=============================================================================
function run(f, request)
  nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, 'number'), ...
    jsonencode(request));
end
%=============================================================================
function apply(f, op)
  run(f, struct('action', 'edit', 'item', 'menuop', 'op', op));
end
%=============================================================================
function tf = setsTo(op, name, value)
  tf = strcmp(op.kind, 'set') && isfield(op.values, name) && isequal(op.values.(name), value);
end
%=============================================================================
function [f, ax, h] = oneLine()
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f, 'XLim', [0 10], 'YLim', [0 10]);
  h = line(ax, [2 8], [2 8], 'LineWidth', 3);
  plotedit(f, 'on');
  drawnow();
end
%=============================================================================
function checkMenusByType()
  [f, ax, h] = oneLine();
  [x, y] = nelson.graphics.internal.dataToFigurePixels(ax, 5, 5);
  r = menuAt(f, x, y);
  % the right click selects the object under it
  assert_isequal(char(h.Selected), 'on');
  assert_isequal(entries(r), {'Cut', 'Copy', 'Paste', 'Delete', 'Color...', 'Line Width', ...
    'Line Style', 'Marker', 'Marker Size', 'Open Property Inspector'});
  % the current value is checked
  widths = r.items{6}.children;
  checked = cellfun(@(item) isfield(item, 'checked'), widths);
  assert_isequal(widths{checked}.text, '3.0');
  assert_isequal(numel(widths), 13);
  % the axes, the figure background
  [x, y] = nelson.graphics.internal.dataToFigurePixels(ax, 1, 8);
  assert_isequal(entries(menuAt(f, x, y)), {'Cut', 'Copy', 'Paste', 'Clear Axes', ...
    'Delete', 'Show Legend', 'Grid', 'Color...', 'Font...', 'Line Width', ...
    'Open Property Inspector'});
  assert_isequal(char(h.Selected), 'off');
  assert_isequal(char(ax.Selected), 'on');
  assert_isequal(entries(menuAt(f, 5, 5)), {'Paste', 'Color...', 'Close Figure', ...
    'Open Property Inspector'});
  % a right click on a selected object keeps the selection of several objects
  h.Selected = 'on';
  ax.Selected = 'on';
  [x, y] = nelson.graphics.internal.dataToFigurePixels(ax, 5, 5);
  menuAt(f, x, y);
  assert_isequal(char(ax.Selected), 'on');
  close(f);
  % annotations, texts, legends and colorbars
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  an = annotation(f, 'arrow', [0.1 0.4], [0.5 0.5]);
  tb = annotation(f, 'textbox', [0.6 0.6 0.3 0.2], 'String', 'box');
  plotedit(f, 'on');
  drawnow();
  r = menuAt(f, 100, 150);
  assert_isequal(char(an.Selected), 'on');
  assert_isequal(entries(r), {'Cut', 'Copy', 'Paste', 'Delete', 'Color...', 'Line Width', ...
    'Line Style', 'Head Style', 'Head Size', 'Open Property Inspector'});
  % on its text
  r = menuAt(f, 250, 225);
  assert_isequal(char(tb.Selected), 'on');
  assert_istrue(any(strcmp(entries(r), 'Fit Box to Text')));
  assert_istrue(any(strcmp(entries(r), 'Interpreter')));
  close(f);
end
%=============================================================================
function checkPropertyEntries()
  % an entry is an undo step; the same entry for several selected objects
  [f, ax, h] = oneLine();
  g = line(ax, [2 8], [8 2], 'LineWidth', 1);
  [x, y] = nelson.graphics.internal.dataToFigurePixels(ax, 3, 3);
  r = menuAt(f, x, y);
  g.Selected = 'on';
  apply(f, findOp(r, @(op) setsTo(op, 'LineWidth', 6)));
  assert_isequal([h.LineWidth, g.LineWidth], [6 6]);
  run(f, struct('action', 'undo'));
  assert_isequal([h.LineWidth, g.LineWidth], [3 1]);
  run(f, struct('action', 'redo'));
  assert_isequal([h.LineWidth, g.LineWidth], [6 6]);
  apply(f, findOp(r, @(op) setsTo(op, 'LineStyle', '--')));
  apply(f, findOp(r, @(op) setsTo(op, 'Marker', 'square')));
  assert_isequal(char(h.LineStyle), '--');
  assert_isequal(char(h.Marker), 'square');
  run(f, struct('action', 'undo'));
  assert_isequal(char(h.Marker), 'none');
  assert_isequal(char(h.LineStyle), '--');
  % a value the objects have already is no step
  h.Selected = 'off';
  apply(f, struct('kind', 'set', 'values', struct('LineStyle', '--')));
  run(f, struct('action', 'undo'));
  assert_isequal(char(h.LineStyle), '-');
  close(f);
end
%=============================================================================
function checkColorFontText()
  [f, ax, h] = oneLine();
  [x, y] = nelson.graphics.internal.dataToFigurePixels(ax, 5, 5);
  r = menuAt(f, x, y);
  op = findOp(r, @(op) strcmp(op.kind, 'color'));
  assert_isequal(op.property, 'Color');
  assert_isequal(op.value, sprintf('#%02x%02x%02x', round(255 * h.Color)));
  apply(f, struct('kind', 'set', 'values', struct('Color', [1 0 0])));
  assert_isequal(h.Color, [1 0 0]);
  t = text(ax, 1, 1, 'first');
  h.Selected = 'off';
  t.Selected = 'on';
  apply(f, struct('kind', 'set', 'values', struct('FontName', 'Courier New', ...
    'FontSize', 14, 'FontWeight', 'bold', 'FontAngle', 'italic')));
  assert_isequal({char(t.FontName), t.FontSize, char(t.FontWeight), char(t.FontAngle)}, ...
    {'Courier New', 14, 'bold', 'italic'});
  apply(f, struct('kind', 'set', 'values', struct('String', ['one', newline, 'two'])));
  assert_isequal(cellstr(t.String), {'one'; 'two'});
  run(f, struct('action', 'undo'));
  assert_isequal(char(t.String), 'first');
  close(f);
end
%=============================================================================
function checkLegendClearColormap()
  [f, ax, h] = oneLine();
  h.DisplayName = 'data';
  [x, y] = nelson.graphics.internal.dataToFigurePixels(ax, 1, 8);
  r = menuAt(f, x, y);
  apply(f, findOp(r, @(op) strcmp(op.kind, 'legend')));
  assert_istrue(isgraphics(ax.Legend));
  r = menuAt(f, x, y);
  assert_istrue(any(strcmp(entries(r), 'Hide Legend')));
  run(f, struct('action', 'undo'));
  assert_istrue(isempty(ax.Legend) || ~isgraphics(ax.Legend));
  % Grid sets the grid of the three rulers
  apply(f, findOp(r, @(op) strcmp(op.kind, 'set') && isfield(op.values, 'XGrid')));
  assert_isequal({char(ax.XGrid), char(ax.YGrid)}, {'on', 'on'});
  % Clear Axes takes the children away, the undo puts them back
  apply(f, findOp(r, @(op) strcmp(op.kind, 'clear')));
  assert_istrue(isempty(ax.Children));
  run(f, struct('action', 'undo'));
  assert_isequal(numel(ax.Children), 1);
  % the colormaps of a colorbar
  cb = colorbar(ax);
  drawnow();
  ax.Selected = 'off';
  cb.Selected = 'on';
  apply(f, struct('kind', 'colormap', 'value', 'hot'));
  assert_isequal(cb.Colormap, hot(256));
  run(f, struct('action', 'undo'));
  assert_isfalse(isequal(cb.Colormap, hot(256)));
  close(f);
end
%=============================================================================
function checkObjectContextMenus()
  % outside the plot edit mode, a right click opens the ContextMenu of the object
  % under it, else of the first of its parents that has one
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f, 'XLim', [0 10], 'YLim', [0 10]);
  h = line(ax, [2 8], [2 8], 'LineWidth', 3);
  t = text(ax, 1, 9, 'note', 'FontSize', 20);
  lineMenu = uicontextmenu(f);
  uimenu(lineMenu, 'Text', 'Line item');
  h.ContextMenu = lineMenu;
  axesMenu = uicontextmenu(f);
  uimenu(axesMenu, 'Text', 'Axes item');
  ax.ContextMenu = axesMenu;
  drawnow();
  n = nelson.graphics.internal.webGraphicsHandle(f, 'number');
  ask = @(x, y) jsondecode(nelson.graphics.internal.webFigureAction(n, ...
    jsonencode(struct('action', 'objectmenu', 'x', x, 'y', y))));
  [x, y] = nelson.graphics.internal.dataToFigurePixels(ax, 5, 5);
  r = ask(x, y);
  assert_isequal(r.menu.items(1).text, 'Line item');
  assert_isequal(r.menu.objectHandle, nelson.graphics.internal.webGraphicsHandle(h, 'number'));
  assert_isequal(r.menu.menuHandle, nelson.graphics.internal.webGraphicsHandle(lineMenu, 'number'));
  % the text has none: the menu of its axes
  [x, y] = nelson.graphics.internal.dataToFigurePixels(ax, 1.3, 9);
  r = ask(x, y);
  assert_isequal(r.menu.items(1).text, 'Axes item');
  assert_isequal(r.menu.objectHandle, nelson.graphics.internal.webGraphicsHandle(ax, 'number'));
  % a text with its own menu
  t.ContextMenu = lineMenu;
  r = ask(x, y);
  assert_isequal(r.menu.objectHandle, nelson.graphics.internal.webGraphicsHandle(t, 'number'));
  % the figure background, without a menu
  r = ask(5, 5);
  assert_istrue(isempty(r.menu));
  close(f);
end
%=============================================================================
