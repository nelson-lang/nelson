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
G1 = graph([1 1 2 2 3 4], [2 3 3 4 4 5], [2 4 1 7 3 1]);
D1 = digraph([1 1 2 3 3 4 5], [2 3 4 4 5 6 6], [16 13 12 9 14 20 4]);
%=============================================================================
% layered layout: layers from the top, balanced positions in each layer, first position 1
[nc, ec] = layoutcoords(D1, 'layered');
asserts.isequal(nc, [1.5 4; 1 3; 2 3; 1 2; 2 2; 1.5 1]);
asserts.isequal(ec{1}, [1.5 4; 1 3]);
asserts.isequal(ec{6}, [1 2; 1.5 1]);
asserts.isequal(layoutcoords(G1, 'layered'), [1.5 5; 1 4; 2 3; 1.5 2; 1.5 1]);
asserts.isequal(layoutcoords(D1, 'layered', 'Direction', 'right'), [1 1.5; 2 1; 2 2; 3 1; 3 2; 4 1.5]);
asserts.isequal(layoutcoords(D1, 'layered', 'Direction', 'up'), [1.5 1; 1 2; 2 2; 1 3; 2 3; 1.5 4]);
asserts.isequal(layoutcoords(D1, 'layered', 'Sources', 3), [1 4; 1 3; 2 5; 1.5 2; 3 4; 2 1]);
D = digraph([1 1 2 2 3 3], [2 3 4 5 6 7]);
asserts.isequal(layoutcoords(D, 'layered'), [2.5 3; 1.5 2; 3.5 2; 1 1; 2 1; 3 1; 4 1]);
asserts.isequal(layoutcoords(digraph([1 1 1], [2 3 4]), 'layered'), [2 2; 1 1; 2 1; 3 1]);
asserts.isequal(layoutcoords(digraph([1 2], [3 3]), 'layered'), [1 2; 2 2; 1.5 1]);
asserts.isequal(layoutcoords(digraph([], [], [], 3), 'layered'), [1 1; 2 1; 3 1]);
asserts.isequal(layoutcoords(graph([1 2], [2 3]), 'layered'), [1 3; 1 2; 1 1]);
asserts.isequal(layoutcoords(digraph([1 2], [2 3]), 'layered', 'Direction', 'left'), [3 1; 2 1; 1 1]);
%=============================================================================
% the given sources alone fill the first layer, the given sinks alone the last one
nc = layoutcoords(digraph([1 3], [2 2]), 'layered', 'Sources', 1);
asserts.isequal(nc(:, 2), [3; 1; 2]);
nc = layoutcoords(digraph([1 1], [2 3]), 'layered', 'Sinks', 2);
asserts.isequal(nc(:, 2), [3; 1; 2]);
nc = layoutcoords(digraph([1 2 3], [2 3 4]), 'layered', 'Sinks', 1);
asserts.isequal(nc(:, 2), [1; 4; 3; 2]);
% an edge between two sources does not separate their layers
nc = layoutcoords(digraph([1 1 2], [2 3 4]), 'layered', 'Sources', [1 3]);
asserts.isequal(nc, [1 3; 1 2; 2 3; 1 1]);
% undirected graph: the edges point toward the given sinks
nc = layoutcoords(graph([1 2 3], [2 3 4]), 'layered', 'Sinks', 2);
asserts.isequal(nc, [1 2; 1.5 1; 2 2; 2 3]);
nc = layoutcoords(graph([1 2 2], [2 3 4]), 'layered', 'Sinks', [3 4]);
asserts.isequal(nc, [1.5 3; 1.5 2; 1 1; 2 1]);
%=============================================================================
% axes of a graph plot: a box, no ticks for a layout, limits padded around the nodes
f = figure('Visible', 'off');
h = plot(D1, 'Layout', 'layered');
ax = gca;
asserts.isequal(char(ax.Box), 'on');
asserts.isequal(ax.XTick, []);
asserts.isequal(ax.YTick, []);
asserts.isequal(ax.XTickMode, 'manual');
asserts.isapprox(ax.XLim, [0.84 2.16], 1e-12);
asserts.isapprox(ax.YLim, [0.52 4.48], 1e-12);
asserts.isequal(h.NodeCData, []);
asserts.isequal(h.EdgeCData, []);
close(f);
%=============================================================================
% given coordinates keep automatic ticks
f = figure('Visible', 'off');
h = plot(G1, 'XData', [0 1 2 3 4], 'YData', [0 1 0 1 0]);
ax = gca;
asserts.isequal(ax.XTickMode, 'auto');
asserts.isapprox(ax.XLim, [-0.64 4.64], 1e-12);
asserts.isapprox(ax.YLim, [-0.16 1.16], 1e-12);
asserts.isapprox(ax.YTick, [0 0.2 0.4 0.6 0.8 1], 1e-12);
close(f);
f = figure('Visible', 'off');
h = plot(G1, 'XData', [0 1 2 3 4], 'YData', [0 0 0 0 0]);
ax = gca;
asserts.isequal(ax.YLim, [-1 1]);
close(f);
%=============================================================================
% an empty graph
f = figure('Visible', 'off');
h = plot(graph());
ax = gca;
asserts.isequal(ax.XLim, [0 1]);
asserts.isequal(ax.XTick, []);
asserts.isequal(char(ax.Box), 'on');
close(f);
%=============================================================================
