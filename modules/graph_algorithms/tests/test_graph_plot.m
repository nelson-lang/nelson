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
G = graph([1 1 2 3], [2 3 4 4]);
h = plot(G);
assert_isequal(class(h), 'nelson.graphics.chart.primitive.GraphPlot');
assert_isequal(h.Type, 'graphplot');
assert_isequal(numel(h.XData), 4);
assert_isequal(numel(h.YData), 4);
assert_isequal(h.NodeLabel, {'1', '2', '3', '4'});
assert_isequal(h.NodeLabelMode, 'auto');
assert_isequal(h.EdgeLabel, {});
assert_isequal(h.EdgeLabelMode, 'manual');
assert_isequal(char(h.ShowArrows), 'off');
assert_isequal(h.MarkerSize, 4);
assert_isequal(h.LineWidth, 0.5);
assert_isequal(h.EdgeAlpha, 0.5);
assert_isequal(h.Marker, 'o');
assert_isequal(h.LineStyle, '-');
assert_isequal(h.NodeColor, [0.066 0.443 0.745]);
assert_isequal(h.NodeColorMode, 'auto');
close(f);
%=============================================================================
f = figure('Visible', 'off');
D = digraph({'a', 'b', 'c'}, {'b', 'c', 'a'}, [5 6 7]);
h = plot(D);
assert_isequal(char(h.ShowArrows), 'on');
assert_isequal(h.NodeLabel, {'a', 'b', 'c'});
h.EdgeLabelMode = 'auto';
assert_isequal(h.EdgeLabel, {'5', '6', '7'});
h.NodeLabel = {'x', 'y', 'z'};
assert_isequal(h.NodeLabelMode, 'manual');
h.NodeLabelMode = 'auto';
assert_isequal(h.NodeLabel, {'a', 'b', 'c'});
h.NodeColor = 'r';
assert_isequal(h.NodeColor, [1 0 0]);
assert_isequal(h.NodeColorMode, 'manual');
h.NodeColorMode = 'auto';
assert_isequal(h.NodeColor, [0.066 0.443 0.745]);
h.NodeCData = [1 2 3];
assert_isequal(h.NodeColor, 'flat');
h.EdgeColor = [1 0 0; 0 1 0; 0 0 1];
assert_isequal(size(h.EdgeColor), [3 3]);
h.Marker = {'o', 's', 'd'};
assert_isequal(h.Marker, {'o', 'square', 'diamond'});
assert_checkerror('h.Marker = ''bad'';', sprintf('Got error for property: Marker\nInvalid property value: bad.'));
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = plot(G, '--sr');
assert_isequal(h.LineStyle, '--');
assert_isequal(h.Marker, 'square');
assert_isequal(h.NodeColor, [1 0 0]);
assert_isequal(h.EdgeColor, [1 0 0]);
close(f);
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
h = plot(ax, G, 'NodeColor', 'k', 'LineWidth', 2);
assert_isequal(h.Parent, ax);
assert_isequal(h.NodeColor, [0 0 0]);
assert_isequal(h.LineWidth, 2);
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = plot(G, 'XData', [1 2 3 4], 'YData', [4 3 2 1]);
assert_isequal(h.XData, [1 2 3 4]);
assert_isequal(h.YData, [4 3 2 1]);
assert_checkerror('plot(G, ''XData'', [1 2], ''YData'', [1 2])', 'XData, YData and ZData must have one value per node.');
close(f);
%=============================================================================
% more than 100 nodes: no labels, smaller markers
f = figure('Visible', 'off');
B = graph(1:149, 2:150);
h = plot(B);
assert_isequal(h.NodeLabelMode, 'manual');
assert_isequal(h.NodeLabel, {});
assert_isequal(h.MarkerSize, 2);
close(f);
%=============================================================================
