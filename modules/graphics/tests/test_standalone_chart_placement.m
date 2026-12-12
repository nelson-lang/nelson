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
% piechart, donutchart and bubblecloud take the place of the current axes: its subplot
% cell, its tile in a tiled layout; a ui container can hold them.
%=============================================================================
f = figure('Visible', 'off');
t = tiledlayout(f, 2, 2);
nexttile(t);
ax = nexttile(t, 3);
p = piechart([1 2 3]);
assert_isequal(p.Parent, t);
assert_isequal(p.Layout.Tile, 3);
assert_isfalse(isgraphics(ax));
assert_isequal(f.CurrentAxes, p);
% given the layout, the chart replaces its current axes
ax = nexttile(t, 4);
d = donutchart(t, [1 2]);
assert_isequal(d.Layout.Tile, 4);
assert_isfalse(isgraphics(ax));
% given an empty layout, the next empty tile
t2 = tiledlayout(figure('Visible', 'off'), 1, 3);
p2 = piechart(t2, [1 1]);
assert_isequal(p2.Layout.Tile, 1);
close(ancestor(t2, 'figure'));
close(f);
%=============================================================================
f = figure('Visible', 'off');
pn = uipanel(f, 'Position', [0.5 0.5 0.5 0.5]);
d = donutchart(pn, [1 2]);
assert_isequal(d.Parent, pn);
b = bubblecloud(pn, [5 10 20]);
assert_isequal(b.Parent, pn);
close(f);
%=============================================================================
f = figure('Visible', 'off');
plot(1:3);
b = bubblecloud([5 10 20], {'a', 'b', 'c'});
assert_isequal(numel(f.Children), 1);
assert_isequal(f.CurrentAxes, b);
clf(f);
ax = subplot(2, 2, 3);
position = ax.Position;
b = bubblecloud([5 10 20], {'a', 'b', 'c'});
assert_isapprox(b.Position, position, 1e-6);
subplot(2, 2, 2);
b2 = bubblecloud([5 10 20], {'a', 'b', 'c'});
assert_istrue(isgraphics(b));
assert_isequal(numel(f.Children), 2);
clf(f);
t = tiledlayout(f, 1, 2);
nexttile(t);
ax = nexttile(t);
b = bubblecloud(t, [5 10 20]);
assert_isequal(b.Layout.Tile, 2);
assert_isfalse(isgraphics(ax));
% held axes cannot receive a cloud
clf(f);
plot(1:3);
hold on
msg = 'Adding a bubblecloud to an axes is not supported. Turn hold off.';
assert_checkerror('bubblecloud([1 2])', msg);
close(f);
%=============================================================================
% 'flat' edges take the color of the group, whatever FaceColor is
f = figure('Visible', 'off');
b = bubblecloud([5 10 20], 'FaceColor', [0.2 0.7 0.3], 'EdgeColor', 'flat');
bubbles = findobj(allchild(b.Children), 'flat', 'Type', 'patch');
assert_istrue(~isempty(bubbles));
order = b.ColorOrder;
assert_isapprox(bubbles(1).EdgeColor, order(1, :), 1e-6);
% set afterwards, then back to a color
b.EdgeColor = 'k';
bubbles = findobj(allchild(b.Children), 'flat', 'Type', 'patch');
assert_isequal(bubbles(1).EdgeColor, [0 0 0]);
b.EdgeColor = 'flat';
bubbles = findobj(allchild(b.Children), 'flat', 'Type', 'patch');
assert_isapprox(bubbles(1).EdgeColor, order(1, :), 1e-6);
assert_isapprox(bubbles(1).FaceColor, [0.2 0.7 0.3], 1e-6);
close(f);
%=============================================================================
