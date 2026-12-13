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
G = graph({'a', 'a', 'b', 'c'}, {'b', 'c', 'd', 'd'});
h = plot(G);
highlight(h, [1 3]);
assert_isequal(h.MarkerSize, [8 4 8 4]);
highlight(h, 'a', 'b');
assert_isequal(h.LineWidth, [2.5 0.5 0.5 0.5]);
highlight(h, {'c'}, 'NodeColor', 'r');
assert_isequal(h.NodeColor(3, :), [1 0 0]);
assert_isequal(h.NodeColor(1, :), [0.066 0.443 0.745]);
highlight(h, 'Edges', 4, 'EdgeColor', 'g', 'LineWidth', 3);
assert_isequal(h.EdgeColor(4, :), [0 1 0]);
assert_isequal(h.LineWidth(4), 3);
highlight(h, [1 2], 'Marker', 's');
assert_isequal(h.Marker, {'square', 'square', 'o', 'o'});
% a subgraph: its nodes and edges
T = graph({'a', 'b'}, {'b', 'd'});
T = addnode(T, {'c'});
T = reordernodes(T, {'a', 'b', 'c', 'd'});
highlight(h, T, 'EdgeColor', 'k');
assert_isequal(h.EdgeColor(1, :), [0 0 0]);
assert_isequal(h.EdgeColor(3, :), [0 0 0]);
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = plot(G);
labelnode(h, [1 2], {'first', 'second'});
assert_isequal(h.NodeLabel, {'first', 'second', 'c', 'd'});
assert_isequal(h.NodeLabelMode, 'manual');
labelnode(h, 'd', 'last');
assert_isequal(h.NodeLabel{4}, 'last');
labeledge(h, 1, 'e1');
assert_isequal(h.EdgeLabel, {'e1', '', '', ''});
labeledge(h, 'c', 'd', 42);
assert_isequal(h.EdgeLabel{4}, '42');
assert_checkerror('labelnode(h, 9, ''x'')', 'Node IDs must be node indices, node names or a logical vector with one value per node.');
assert_checkerror('labeledge(h, 9, ''x'')', 'Edge indices must be positive integers not larger than the number of edges, or a logical vector with one value per edge.');
close(f);
%=============================================================================
f = figure('Visible', 'off');
D = digraph([1 1 2], [2 3 3]);
h = plot(D, 'Layout', 'force');
layout(h, 'layered');
assert_isequal(h.XData, [1.5 1 1.5]);
assert_isequal(h.YData, [3 2 1]);
layout(h, 'circle');
assert_isapprox(h.XData(1), 1, 1e-12);
layout(h, 'force3');
assert_isequal(numel(h.ZData), 3);
layout(h);
assert_isequal(h.ZData, zeros(1, 3));
assert_checkerror('layout(42)', 'First argument must be a GraphPlot object.');
close(f);
%=============================================================================
