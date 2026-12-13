%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% breadth-first discovery order: neighbours by increasing index
G = graph([1 1 1 1 2 2 2 2 2], [3 5 4 2 6 10 7 9 8]);
assert_isequal(bfsearch(G, 2), [2; 1; 6; 7; 8; 9; 10; 3; 4; 5]);
assert_isequal(dfsearch(G, 7), [7; 2; 1; 3; 4; 5; 6; 8; 9; 10]);
%=============================================================================
% all events of a breadth-first search
G = digraph([1 1 1 2 3 3 3 4 6], [2 4 5 5 6 7 4 1 4]);
T = bfsearch(G, 1, 'allevents');
assert_isequal(T.Properties.VariableNames, {'Event', 'Node', 'Edge', 'EdgeIndex'});
assert_isequal(cellstr(T.Event)', {'startnode', 'discovernode', 'edgetonew', 'discovernode', 'edgetonew', 'discovernode', 'edgetonew', 'discovernode', 'finishnode', 'edgetodiscovered', 'finishnode', 'edgetofinished', 'finishnode', 'finishnode'});
assert_isequal(T.Node', [1 1 NaN 2 NaN 4 NaN 5 1 NaN 2 NaN 4 5]);
assert_isequal(T.Edge(~isnan(T.Edge(:, 1)), :), [1 2; 1 4; 1 5; 2 5; 4 1]);
assert_isequal(T.EdgeIndex(~isnan(T.EdgeIndex))', [1 2 3 4 8]);
assert_istrue(any(T.Event == 'edgetonew'));
%=============================================================================
% depth-first search with all events
A = [0 1 0 1 1 0 0; 0 0 0 0 0 0 0; 0 0 0 1 0 1 1; 0 0 0 0 0 1 0; 0 0 0 0 0 0 0; 0 0 0 0 0 0 0; 0 0 0 0 0 0 0];
G = digraph(A);
T = dfsearch(G, 3, 'allevents');
assert_isequal(cellstr(T.Event)', {'startnode', 'discovernode', 'edgetonew', 'discovernode', 'edgetonew', 'discovernode', 'finishnode', 'finishnode', 'edgetofinished', 'edgetonew', 'discovernode', 'finishnode', 'finishnode'});
assert_isequal(T.EdgeIndex(~isnan(T.EdgeIndex))', [4 7 5 6]);
%=============================================================================
% restart from the smallest undiscovered node
G = digraph([1 1 2 2 2 3 4 7 8 8 8 8], [3 4 7 5 6 2 6 2 9 10 11 12]);
T = bfsearch(G, 2, {'edgetonew', 'edgetofinished', 'startnode'}, 'Restart', true);
assert_isequal(T.Node(~isnan(T.Node))', [2 1 8]);
assert_isequal(T.EdgeIndex(~isnan(T.EdgeIndex))', [3 4 5 8 1 2 6 7 9 10 11 12]);
T = dfsearch(G, 4, {'edgetonew', 'edgetodiscovered', 'edgetofinished', 'startnode'}, 'Restart', true);
assert_isequal(cellstr(T.Event(T.Event ~= 'startnode'))', {'edgetonew', 'edgetonew', 'edgetonew', 'edgetonew', 'edgetofinished', 'edgetonew', 'edgetodiscovered', 'edgetofinished', 'edgetonew', 'edgetonew', 'edgetonew', 'edgetonew'});
assert_isequal(T.EdgeIndex(~isnan(T.EdgeIndex))', [7 1 6 3 4 5 8 2 9 10 11 12]);
%=============================================================================
% single edge event: end nodes and edge indices
g = digraph([1 2 3 3 3 3 4 5 6 7 8 9 9 9 10], [7 6 1 5 6 8 2 4 4 3 7 1 6 8 2]);
[e, idx] = dfsearch(g, 1, 'edgetodiscovered', 'Restart', true);
assert_isequal(e, [3 1; 6 4; 8 7]);
assert_isequal(idx, [3; 9; 11]);
assert_istrue(isdag(flipedge(g, idx)));
%=============================================================================
% undirected graph: each edge is examined once
G = graph([1 2 3], [2 3 1]);
T = bfsearch(G, 1, {'edgetonew', 'edgetodiscovered', 'edgetofinished'});
assert_isequal(T.EdgeIndex, [1; 2; 1; 3; 2; 3]);
T = dfsearch(G, 1, {'edgetonew', 'edgetodiscovered', 'edgetofinished'});
assert_isequal(T.EdgeIndex, [1; 1; 3; 2; 3; 2]);
% a single event gives a vector, edge indices only for an edge event
assert_isequal(bfsearch(G, 1, {'discovernode'}), [1; 2; 3]);
[T, E] = bfsearch(G, 1, 'edgetonew');
assert_isequal(T, [1 2; 1 3]);
assert_isequal(E, [1; 2]);
msg = _('Edge indices are returned only for a single edgetonew, edgetodiscovered or edgetofinished event.');
assert_checkerror('[T, E] = bfsearch(G, 1);', msg);
assert_checkerror('[T, E] = dfsearch(G, 1, ''allevents'');', msg);
assert_checkerror('[T, E] = bfsearch(G, 1, {''edgetonew'', ''edgetofinished''});', msg);
%=============================================================================
% node names
G = graph({'a', 'a', 'b'}, {'b', 'c', 'd'});
assert_isequal(bfsearch(G, 'a'), {'a'; 'b'; 'c'; 'd'});
assert_isequal(dfsearch(G, 'a', 'edgetonew'), {'a', 'b'; 'b', 'd'; 'a', 'c'});
%=============================================================================
assert_checkerror('bfsearch(graph(1, 2), 1, ''nosuchevent'')', _('Unknown search event: nosuchevent.'));
%=============================================================================
