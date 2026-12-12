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
close all
%=============================================================================
% the insert gallery of the figure window
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:5);
h = nelson.graphics.internal.webGraphicsHandle(f, 'number');
act = @(s) jsondecode(nelson.graphics.internal.webFigureAction(h, jsonencode(s)));
%=============================================================================
% the state reads what the axes already shows
s = act(struct('action', 'insertstate'));
asserts.isequal(s.insert.kind, 'cartesian');
asserts.isfalse(s.insert.is3d);
asserts.isfalse(s.insert.title);
asserts.isfalse(s.insert.legend);
asserts.isfalse(s.insert.grid);
%=============================================================================
% a label takes a placeholder and opens for editing; its edit shares its history step
r = act(struct('action', 'insert', 'item', 'title', 'historyGroup', 'title-1'));
asserts.isequal(ax.Title.String, 'Title');
asserts.isequal(r.edit.text, 'Title');
asserts.isequal(numel(r.edit.box), 4);
asserts.istrue(all(r.edit.box(1:2) > 0 & r.edit.box(1:2) < 1));
act(struct('action', 'insert', 'item', 'text', 'handle', r.edit.handle, ...
  'text', 'Growth', 'historyGroup', 'title-1'));
asserts.isequal(ax.Title.String, 'Growth');
r = act(struct('action', 'insert', 'item', 'xlabel'));
asserts.isequal(ax.XLabel.String, 'X Label');
%=============================================================================
% legend, colorbar and grids toggle
act(struct('action', 'insert', 'item', 'legend'));
asserts.isfalse(isempty(ax.Legend));
act(struct('action', 'insert', 'item', 'colorbar'));
asserts.isfalse(isempty(ax.Colorbar));
act(struct('action', 'insert', 'item', 'grid'));
asserts.isequal(char(ax.XGrid), 'on');
asserts.isequal(char(ax.YGrid), 'on');
act(struct('action', 'insert', 'item', 'ygrid'));
asserts.isequal(char(ax.YGrid), 'off');
s = act(struct('action', 'insertstate'));
asserts.istrue(s.insert.title);
asserts.istrue(s.insert.xlabel);
asserts.istrue(s.insert.legend);
asserts.istrue(s.insert.colorbar);
asserts.istrue(s.insert.xgrid);
asserts.isfalse(s.insert.grid);
act(struct('action', 'insert', 'item', 'legend'));
asserts.istrue(isempty(ax.Legend));
%=============================================================================
% an annotation follows the dragged points; a click gives a default size
r = act(struct('action', 'insert', 'item', 'textbox', 'x', [0.2, 0.4], 'y', [0.8, 0.7], ...
  'historyGroup', 'textbox-1'));
box = findall(f, 'Type', 'textboxshape');
asserts.isequal(numel(box), 1);
asserts.isapprox(box.Position, [0.2, 0.7, 0.2, 0.1], 1e-12);
act(struct('action', 'insert', 'item', 'text', 'handle', r.edit.handle, ...
  'text', ['Peak', newline, 'here'], 'historyGroup', 'textbox-1'));
asserts.isequal(box.String(:), {'Peak'; 'here'});
act(struct('action', 'insert', 'item', 'arrow', 'x', [0.5, 0.5], 'y', [0.5, 0.5]));
arrow = findall(f, 'Type', 'arrowshape');
asserts.isapprox([arrow.X, arrow.Y], [0.5, 0.7, 0.5, 0.4], 1e-12);
%=============================================================================
% undo removes an annotation and redo brings it back with its text
act(struct('action', 'undo'));
asserts.istrue(isempty(findall(f, 'Type', 'arrowshape')));
act(struct('action', 'undo'));
asserts.istrue(isempty(findall(f, 'Type', 'textboxshape')));
act(struct('action', 'redo'));
box = findall(f, 'Type', 'textboxshape');
asserts.isequal(box.String(:), {'Peak'; 'here'});
asserts.isapprox(box.Position, [0.2, 0.7, 0.2, 0.1], 1e-12);
act(struct('action', 'undo'));
% a toggle undoes by toggling again
act(struct('action', 'undo'));
asserts.isfalse(isempty(ax.Legend));
act(struct('action', 'undo'));
asserts.isequal(char(ax.YGrid), 'on');
act(struct('action', 'undo'));
asserts.isequal(char(ax.XGrid), 'off');
act(struct('action', 'undo'));
asserts.istrue(isempty(ax.Colorbar));
act(struct('action', 'undo'));
asserts.istrue(isempty(ax.Legend));
act(struct('action', 'undo'));
asserts.istrue(isempty(ax.XLabel.String));
% the label and its edit go in one step
act(struct('action', 'undo'));
asserts.istrue(isempty(ax.Title.String));
act(struct('action', 'redo'));
asserts.isequal(ax.Title.String, 'Growth');
%=============================================================================
% the text under a point opens for editing: annotations, then axes labels
g = figure('Visible', 'off');
gx = axes(g);
plot(gx, 1:5);
title(gx, 'Growth');
xlabel(gx, 'Time');
annotation(g, 'textbox', [0.2, 0.7, 0.2, 0.1], 'String', 'Note');
annotation(g, 'textarrow', [0.6, 0.7], [0.3, 0.5], 'String', 'Peak');
drawnow();
hgx = nelson.graphics.internal.webGraphicsHandle(g, 'number');
textAt = @(x, y) jsondecode(nelson.graphics.internal.webFigureAction(hgx, ...
  jsonencode(struct('action', 'textat', 'x', x, 'y', y))));
r = textAt(0.3, 0.75);
asserts.isequal(r.edit.text, 'Note');
r = textAt(0.6, 0.3);
asserts.isequal(r.edit.text, 'Peak');
units = gx.Title.Units;
gx.Title.Units = 'normalized';
extent = gx.Title.Extent;
gx.Title.Units = units;
inner = gx.Position;
r = textAt(inner(1) + inner(3) * (extent(1) + extent(3) / 2), ...
  inner(2) + inner(4) * (extent(2) + extent(4) / 2));
asserts.isequal(r.edit.text, 'Growth');
asserts.isequal(r.edit.handle, nelson.graphics.internal.webGraphicsHandle(gx.Title, 'number'));
asserts.istrue(isempty(fieldnames(textAt(0.5, 0.5))));
close(g);
%=============================================================================
% an annotation moves and resizes through the history; the figure window lists it
g = figure('Visible', 'off');
plot(axes(g), 1:5);
arrow = annotation(g, 'arrow', [0.6, 0.7], [0.3, 0.5]);
note = annotation(g, 'textbox', [0.2, 0.7, 0.2, 0.1], 'String', 'Note');
hg = nelson.graphics.internal.webGraphicsHandle(g, 'number');
place = @(s) jsondecode(nelson.graphics.internal.webFigureAction(hg, jsonencode(s)));
dl = jsondecode(nelson.graphics.internal.webDisplayList(g));
asserts.isequal(numel(dl.annotations), 2);
asserts.isequal(dl.annotations(1).kind, 'line');
asserts.isapprox(dl.annotations(1).position(:)', [0.6, 0.3, 0.1, 0.2], 1e-9);
asserts.isequal(dl.annotations(2).kind, 'box');
place(struct('action', 'insert', 'item', 'place', 'handle', nelson.graphics.internal.webGraphicsHandle(arrow, ...
  'number'), ...
  'position', [0.1, 0.1, 0.2, 0.3], 'historyGroup', 'insert-1'));
asserts.isapprox([arrow.X, arrow.Y], [0.1, 0.3, 0.1, 0.4], 1e-9);
note.Units = 'pixels';
place(struct('action', 'insert', 'item', 'place', 'handle', nelson.graphics.internal.webGraphicsHandle(note, ...
  'number'), ...
  'position', [0.5, 0.5, 0.3, 0.2], 'historyGroup', 'insert-2'));
asserts.isequal(note.Units, 'pixels');
note.Units = 'normalized';
asserts.isapprox(note.Position, [0.5, 0.5, 0.3, 0.2], 1e-9);
place(struct('action', 'undo'));
asserts.isapprox(note.Position, [0.2, 0.7, 0.2, 0.1], 1e-9);
place(struct('action', 'undo'));
asserts.isapprox([arrow.X, arrow.Y], [0.6, 0.7, 0.3, 0.5], 1e-9);
place(struct('action', 'redo'));
asserts.isapprox([arrow.X, arrow.Y], [0.1, 0.3, 0.1, 0.4], 1e-9);
arrow.Visible = 'off';
dl = jsondecode(nelson.graphics.internal.webDisplayList(g));
asserts.isequal(numel(dl.annotations), 1);
close(g);
%=============================================================================
% a click selects an annotation and shows its handles; Delete removes it, undo
% makes it again
g = figure('Visible', 'off');
plot(axes(g), 1:5);
note = annotation(g, 'textbox', [0.2, 0.7, 0.2, 0.1], 'String', 'Note', 'Color', [1, 0, 0]);
ring = annotation(g, 'ellipse', [0.5, 0.2, 0.2, 0.1]);
twin = annotation(g, 'doublearrow', [0.1, 0.3], [0.1, 0.2]);
hg = nelson.graphics.internal.webGraphicsHandle(g, 'number');
edit = @(s) jsondecode(nelson.graphics.internal.webFigureAction(hg, jsonencode(s)));
edit(struct('action', 'selectannotation', 'handle', nelson.graphics.internal.webGraphicsHandle(note, 'number')));
asserts.isequal(char(note.Selected), 'on');
asserts.isequal(char(ring.Selected), 'off');
% the shapes of the display list that show their selection handles
selectedShapes = @(dl) cellfun(@(s) isfield(s, 'selected') && isequal(s.selected, true), ...
  reshape(dl.annotations, 1, []));
asserts.isequal(selectedShapes(jsondecode(nelson.graphics.internal.webDisplayList(g))), [true, false, false]);
ring.Selected = 'on';
ring.SelectionHighlight = 'off';
asserts.isequal(selectedShapes(jsondecode(nelson.graphics.internal.webDisplayList(g))), [true, false, false]);
edit(struct('action', 'selectannotation', 'handle', nelson.graphics.internal.webGraphicsHandle(ring, 'number')));
asserts.isequal(char(note.Selected), 'off');
asserts.isequal(char(ring.Selected), 'on');
edit(struct('action', 'selectannotation', 'handle', 0));
asserts.isequal(char(note.Selected), 'off');
asserts.isequal(char(ring.Selected), 'off');
% a selection is not a step of the history
edit(struct('action', 'insert', 'item', 'remove', 'handle', nelson.graphics.internal.webGraphicsHandle(note, ...
  'number'), ...
  'historyGroup', 'insert-9'));
edit(struct('action', 'insert', 'item', 'remove', 'handle', nelson.graphics.internal.webGraphicsHandle(twin, ...
  'number'), ...
  'historyGroup', 'insert-9'));
asserts.isequal(numel(findall(g, 'Type', 'textboxshape')), 0);
asserts.isequal(numel(findall(g, 'Type', 'doubleendarrowshape')), 0);
edit(struct('action', 'undo'));
again = findall(g, 'Type', 'textboxshape');
asserts.isequal(numel(again), 1);
asserts.isequal(again.String, {'Note'});
asserts.isequal(again.Color, [1, 0, 0]);
asserts.isapprox(again.Position, [0.2, 0.7, 0.2, 0.1], 1e-9);
twin = findall(g, 'Type', 'doubleendarrowshape');
asserts.isapprox([twin.X, twin.Y], [0.1, 0.3, 0.1, 0.2], 1e-9);
edit(struct('action', 'redo'));
asserts.isequal(numel(findall(g, 'Type', 'textboxshape')), 0);
asserts.isequal(numel(findall(g, 'Type', 'doubleendarrowshape')), 0);
asserts.istrue(isgraphics(ring));
id = '';
try
  edit(struct('action', 'insert', 'item', 'remove', 'handle', ...
    nelson.graphics.internal.webGraphicsHandle(g.CurrentAxes, 'number')));
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:invalidTarget');
close(g);
%=============================================================================
% the text belongs to the figure
g = figure('Visible', 'off');
other = text(axes(g), 0.5, 0.5, 'other');
id = '';
try
  act(struct('action', 'insert', 'item', 'text', 'handle', ...
    nelson.graphics.internal.webGraphicsHandle(other, 'number'), 'text', 'x'));
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:invalidTarget');
id = '';
try
  act(struct('action', 'insert', 'item', 'sparkle'));
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:invalidAction');
%=============================================================================
% a light on a 3-D axes; redo makes it again and the view history keeps working
g = figure('Visible', 'off');
bx = axes(g);
surf(bx, peaks(10));
hg = nelson.graphics.internal.webGraphicsHandle(g, 'number');
act3 = @(s) jsondecode(nelson.graphics.internal.webFigureAction(hg, jsonencode(s)));
s = act3(struct('action', 'insertstate'));
asserts.istrue(s.insert.is3d);
asserts.isfalse(s.insert.light);
act3(struct('action', 'insert', 'item', 'light'));
asserts.isequal(numel(findobj(bx, 'Type', 'light')), 1);
act3(struct('action', 'view', 'azimuth', 10, 'elevation', 20));
act3(struct('action', 'undo'));
act3(struct('action', 'undo'));
asserts.istrue(isempty(findobj(bx, 'Type', 'light')));
act3(struct('action', 'redo'));
act3(struct('action', 'redo'));
asserts.isequal(numel(findobj(bx, 'Type', 'light')), 1);
asserts.isequal(bx.View, [10, 20]);
act3(struct('action', 'undo'));
asserts.isequal(bx.View, [-37.5, 30]);
%=============================================================================
% polar axes show their own grids
p = figure('Visible', 'off');
pax = polaraxes(p);
polarplot(pax, 1:5);
hp = nelson.graphics.internal.webGraphicsHandle(p, 'number');
s = jsondecode(nelson.graphics.internal.webFigureAction(hp, '{"action":"insertstate"}'));
asserts.isequal(s.insert.kind, 'polar');
asserts.istrue(s.insert.rgrid);
nelson.graphics.internal.webFigureAction(hp, '{"action":"insert","item":"thetagrid"}');
asserts.isequal(char(pax.ThetaGrid), 'off');
% the selected polar axes takes its title
pa = nelson.graphics.internal.webGraphicsHandle(pax, 'number');
r = jsondecode(nelson.graphics.internal.webFigureAction(hp, jsonencode(struct('action', 'insert', ...
  'item', 'title', 'axesHandle', pa))));
asserts.isequal(pax.Title.String, 'Title');
asserts.isequal(r.edit.text, 'Title');
% navigation keeps cartesian axes only
id = '';
try
  nelson.graphics.internal.webFigureAction(hp, jsonencode(struct('action', 'fit', 'axesHandle', pa)));
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:invalidAxes');
%=============================================================================
close all
%=============================================================================
