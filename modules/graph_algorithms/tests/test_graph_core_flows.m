%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% maximum flow and minimum cut (internal core)
s = [1 1 2 2 3 4];
t = [2 3 3 4 4 5];
c = [10 5 15 10 10 8];
[v, f, side] = nelson.graph_algorithms.internal.flow('max', 5, s, t, true, c, 1, 5);
assert_isequal(v, 8);
assert_isequal(f(6), 8);
assert_isequal(side', logical([1 1 1 1 0]));
% conservation at the inner nodes
net = accumarray(t', f, [5 1]) - accumarray(s', f, [5 1]);
assert_isequal(net', [-8 0 0 0 8]);
% undirected: flow in either direction
[v, f] = nelson.graph_algorithms.internal.flow('max', 3, [1 2], [2 3], false, [4 6], 3, 1);
assert_isequal(v, 4);
assert_isequal(f', [-4 -4]);
% no path
v = nelson.graph_algorithms.internal.flow('max', 3, 1, 2, true, 5, 1, 3);
assert_isequal(v, 0);
%=============================================================================
% minimum cost flow
s = [1 1 2 3 2];
t = [2 3 4 4 3];
cap = [4 2 3 5 2];
cost = [1 5 4 1 1];
[v, cst, f] = nelson.graph_algorithms.internal.flow('mincost', 4, s, t, true, cap, cost, 1, 4, Inf);
assert_isequal(v, 6);
assert_isequal(cst, 4 * 1 + 2 * 5 + 2 * 4 + 4 * 1 + 2 * 1);
assert_isequal(f', [4 2 2 4 2]);
[v, cst] = nelson.graph_algorithms.internal.flow('mincost', 4, s, t, true, cap, cost, 1, 4, 2);
assert_isequal(v, 2);
assert_isequal(cst, 6);
% negative costs without negative cycle
[v, cst] = nelson.graph_algorithms.internal.flow('mincost', 3, [1 1 2], [2 3 3], true, [1 1 1], [2 5 -1], 1, 3, 1);
assert_isequal(cst, 1);
assert_checkerror('nelson.graph_algorithms.internal.flow(''mincost'', 2, [1 2], [2 1], true, [1 1], [-2 1], 1, 2, 1)', _('The graph has a negative cycle: shortest paths are not defined.'));
%=============================================================================
% Euler circuit and trail
[e, ok] = nelson.graph_algorithms.internal.components('euler', 3, [1 2 3], [2 3 1], true, true);
assert_istrue(ok);
assert_isequal(e', [1 2 3]);
[e, ok] = nelson.graph_algorithms.internal.components('euler', 4, [1 2 3], [2 3 4], true, true);
assert_isfalse(ok);
[e, ok] = nelson.graph_algorithms.internal.components('euler', 4, [1 2 3], [2 3 4], true, false);
assert_istrue(ok);
assert_isequal(e', [1 2 3]);
% undirected: every edge once, consecutive edges share a node
s = [1 1 2 2 3];
t = [2 3 3 4 4];
[e, ok] = nelson.graph_algorithms.internal.components('euler', 4, s, t, false, false);
assert_istrue(ok);
assert_isequal(sort(e'), 1:5);
for k = 1:numel(e) - 1
  assert_istrue(~isempty(intersect([s(e(k)) t(e(k))], [s(e(k + 1)) t(e(k + 1))])));
end
[e, ok] = nelson.graph_algorithms.internal.components('euler', 4, [1 3], [2 4], false, true);
assert_isfalse(ok);
%=============================================================================
% condensation edges between strong components
[bins, ST] = nelson.graph_algorithms.internal.components('condensation', 4, [1 2 2 3], [2 1 3 4], true);
assert_isequal(bins', [1 1 2 3]);
assert_isequal(ST, [1 2; 2 3]);
%=============================================================================
