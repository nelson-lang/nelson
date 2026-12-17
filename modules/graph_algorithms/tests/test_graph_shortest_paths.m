%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% unweighted path: first path found by a breadth-first search
G = digraph([1 1 2 3 3 4 4 6 6 7 8 7 5], [2 3 4 4 5 5 6 1 8 1 3 2 8]);
assert_isequal(shortestpath(G, 7, 8), [7 1 3 5 8]);
%=============================================================================
% positive weights
s = [1 1 1 2 2 6 6 7 7 3 3 9 9 4 4 11 11 8];
t = [2 3 4 5 6 7 8 5 8 9 10 5 10 11 12 10 12 12];
w = [10 10 10 10 10 1 1 1 1 1 1 1 1 1 1 1 1 1];
G = graph(s, t, w);
[P, d] = shortestpath(G, 3, 8);
assert_isequal(P, [3 9 5 7 8]);
assert_isequal(d, 4);
[nn, dist] = nearest(G, 3, 5);
assert_isequal(nn, [9; 10; 5; 11; 4; 7; 12; 6; 8]);
assert_isequal(dist, [1; 1; 2; 2; 3; 3; 3; 4; 4]);
%=============================================================================
% ignoring the weights
s = [1 1 1 1 1 2 2 7 7 9 3 3 1 4 10 8 4 5 6 8];
t = [2 3 4 5 7 6 7 5 9 6 6 10 10 10 11 11 8 8 11 9];
w = [1 1 1 1 3 3 2 4 1 6 2 8 8 9 3 2 10 12 15 16];
G = graph(s, t, w);
[p1, d1] = shortestpath(G, 6, 8);
assert_isequal(p1, [6 3 1 4 8]);
assert_isequal(d1, 14);
[p2, d2] = shortestpath(G, 6, 8, 'Method', 'unweighted');
assert_isequal(p2, [6 9 8]);
assert_isequal(d2, 2);
%=============================================================================
% multigraph: the lightest parallel edge
G = graph([1 1 1 1 1 2 2 3 3 3 4 4], [2 2 2 2 2 3 4 4 5 5 5 2], [2 4 6 8 10 5 3 1 5 6 8 9]);
[P, d, ep] = shortestpath(G, 1, 5);
assert_isequal(P, [1 2 4 3 5]);
assert_isequal(d, 11);
assert_isequal(ep, [1 7 9 10]);
%=============================================================================
% no path, same node
G = digraph([1 2], [2 3], [], 4);
[P, d, ep] = shortestpath(G, 3, 1);
assert_istrue(isempty(P));
assert_isequal(d, Inf);
assert_istrue(isempty(ep));
[P, d] = shortestpath(G, 2, 2);
assert_isequal(P, 2);
assert_isequal(d, 0);
%=============================================================================
% all pairs
G = graph([1 1 1 2 5 5 5 8 9], [2 3 4 5 6 7 8 9 10]);
d = distances(G);
assert_isequal(d(1, :), [0 1 1 1 2 3 3 3 4 5]);
assert_isequal(d(10, :), [5 4 6 6 3 4 4 2 1 0]);
assert_isequal(d, d');
G = graph([1 1 1 1 2 2 3 4 4 5 6], [2 3 4 5 3 6 6 5 7 7 7]);
assert_isequal(distances(G, [1 2 3]), [0 1 1 1 1 2 2; 1 0 1 2 2 1 2; 1 1 0 2 2 1 2]);
G = graph([1 1 1 2 2 3 3 4 5 5 6 7 8 8 10 11], [2 3 10 4 12 5 4 6 6 7 9 8 9 11 11 12]);
assert_isequal(distances(G, [5 7], [2 3]), [3 1; 4 2]);
%=============================================================================
% directed weighted distances
G = digraph([1 1 1 2 5 3 6 4 7 8 8 8], [2 3 4 5 3 6 4 7 2 6 7 5], [100 10 10 10 10 20 10 30 50 10 70 10]);
d = distances(G);
assert_isequal(d(1, :), [0 90 10 10 100 30 40 Inf]);
assert_isequal(d(3, :), [Inf 110 0 30 120 20 60 Inf]);
assert_isequal(d(8, :), [Inf 100 20 20 10 10 50 0]);
d1 = distances(G, 'Method', 'unweighted');
assert_isequal(d1(2, :), [Inf 0 2 4 1 3 5 Inf]);
assert_isequal(d1(8, :), [Inf 2 2 2 1 1 1 0]);
%=============================================================================
% negative weights: Bellman-Ford, acyclic method, errors
G = digraph([1 1 2], [2 3 3], [4 2 -3]);
[P, d] = shortestpath(G, 1, 3);
assert_isequal(P, [1 2 3]);
assert_isequal(d, 1);
[P, d] = shortestpath(G, 1, 3, 'Method', 'acyclic');
assert_isequal(d, 1);
assert_checkerror('shortestpath(digraph([1 2], [2 1], [1 -2]), 1, 2)', _('The graph has a negative cycle: shortest paths are not defined.'));
assert_checkerror('shortestpath(graph(1, 2, -1), 1, 2)', _('Undirected graphs with negative edge weights are not supported: each negative edge is a negative cycle.'));
assert_checkerror('shortestpath(digraph([1 2], [2 1]), 1, 2, ''Method'', ''acyclic'')', _('The graph must be a directed acyclic graph.'));
assert_checkerror('shortestpath(digraph(1, 2, -1), 1, 2, ''Method'', ''positive'')', _('Method ''positive'' requires nonnegative edge weights.'));
%=============================================================================
% incoming direction and names
G = digraph({'a' 'a' 'a' 'b' 'c' 'c' 'e' 'f' 'f'}, {'b' 'c' 'd' 'a' 'a' 'd' 'f' 'a' 'b'}, [1 1 1 2 2 2 2 2 2]);
assert_isequal(sort(nearest(G, 'a', 1)), {'b'; 'c'; 'd'});
assert_isequal(sort(nearest(G, 'a', Inf, 'Direction', 'incoming')), {'b'; 'c'; 'e'; 'f'});
assert_isequal(shortestpath(G, 'e', 'd'), {'e', 'f', 'a', 'd'});
%=============================================================================
% shortest path trees
G = digraph([1 1 2 3 3 4 4 6 6 7 8 7 5], [2 3 4 4 5 5 6 1 8 1 3 2 8]);
[TR, D, E] = shortestpathtree(G, 1);
assert_istrue(isa(TR, 'digraph'));
assert_isequal(numnodes(TR), 8);
assert_isequal(numedges(TR), 6);
assert_isequal(D, [0 1 1 2 2 3 Inf 3]);
assert_isequal(nnz(E), 6);
[TR, D] = shortestpathtree(G, 1, [5 8], 'OutputForm', 'cell');
assert_isequal(TR, {[1 3 5]; [1 3 5 8]});
assert_isequal(D, [2 3]);
[TR, D, E] = shortestpathtree(G, 1, 'OutputForm', 'vector');
assert_isequal(TR, [0 1 1 2 3 4 NaN 5]);
assert_isequal(E(1), 0);
assert_istrue(isnan(E(7)));
% many sources, one target: successors towards the target
[TR, D] = shortestpathtree(G, 'all', 8, 'OutputForm', 'vector');
assert_isequal(TR(8), 0);
assert_isequal(D, [3 3 2 2 1 1 4 0]);
%=============================================================================
