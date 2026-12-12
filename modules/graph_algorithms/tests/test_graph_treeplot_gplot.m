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
f = figure();
treeplot([0 1 1 2 2]);
ax = gca();
lines = findobj(ax, 'Type', 'line');
asserts.isequal(numel(lines), 2);
[x, y] = treelayout([0 1 1 2 2]);
nodes = findobj(ax, 'Type', 'line', 'Marker', 'o');
asserts.isequal(numel(nodes), 1);
asserts.isapprox(nodes.XData, x, 1e-12);
asserts.isapprox(nodes.YData, y, 1e-12);
clf(f);
treeplot([0 1 1], '', 'b');
asserts.isequal(numel(findobj(gca(), 'Type', 'line')), 1);
%=============================================================================
clf(f);
A = [0 1 1; 1 0 0; 1 0 0];
xy = [0 0; 1 0; 0 1];
gplot(A, xy, 'r-');
h = findobj(gca(), 'Type', 'line');
asserts.isequal(numel(h), 1);
[X, Y] = gplot(A, xy);
asserts.isequal(h.XData(:), X);
asserts.isequal(h.YData(:), Y);
close(f);
%=============================================================================
