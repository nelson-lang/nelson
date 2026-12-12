%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% components of an undirected graph
G = graph([1 1 4], [2 3 5], [1 1 1], 6);
assert_isequal(conncomp(G), [1 1 1 2 2 3]);
[bins, sizes] = conncomp(G, 'OutputForm', 'cell');
assert_isequal(bins, {[1 2 3], [4 5], 6});
assert_isequal(sizes, [3 2 1]);
%=============================================================================
% strong components numbered in topological order
G = digraph([1 2 2 3 3 3 4 5 5 5 8 8], [2 3 4 1 4 5 5 3 6 7 9 10]);
assert_isequal(conncomp(G), [4 4 4 4 4 6 5 1 3 2]);
assert_isequal(conncomp(G, 'Type', 'weak'), [1 1 1 1 1 1 1 2 2 2]);
b = conncomp(G);
EN = G.Edges.EndNodes;
assert_istrue(all(b(EN(:, 1)) <= b(EN(:, 2))));
G = digraph([1 2 2 3 3 3 4 5 5 5 8 8 9], [2 3 4 1 4 5 5 3 6 7 9 10 10], [], 20);
[bin, binsize] = conncomp(G, 'Type', 'weak');
assert_isequal(bin, [1 1 1 1 1 1 1 2 2 2 3:12]);
assert_isequal(binsize, [7 3 ones(1, 10)]);
%=============================================================================
% topological sort
A = [0 1 1 0 0 0 0; 0 0 0 1 0 0 0; 0 1 0 1 0 0 1; 0 0 0 0 1 1 0; 0 0 0 0 0 0 0; 0 0 0 0 1 0 0; 0 0 0 0 1 0 0];
G = digraph(A);
assert_isequal(toposort(G), [1 3 7 2 4 6 5]);
assert_isequal(toposort(G, 'Order', 'stable'), [1 3 2 4 6 7 5]);
[n, H] = toposort(G);
assert_isequal(toposort(H, 'Order', 'stable'), 1:7);
assert_checkerror('toposort(digraph([1 2], [2 1]))', _('The graph must be a directed acyclic graph.'));
%=============================================================================
% cycles
assert_istrue(isdag(digraph([1 1 2 2 3 3 4 4 4 5], [2 3 4 5 6 7 8 9 10 4])));
assert_isfalse(isdag(digraph(1, 1)));
assert_isfalse(hascycles(graph([1 1 1 1], [2 3 4 5])));
assert_istrue(hascycles(addedge(graph([1 1 1 1], [2 3 4 5]), 2, 3)));
assert_istrue(hascycles(graph([1 1], [2 2])));
G = digraph([1 1 1 2 3 3 3 4 6], [2 4 5 5 6 7 4 1 4]);
assert_istrue(hascycles(G));
assert_isfalse(isdag(G));
%=============================================================================
% transitive closure and reduction
G = digraph([1 2 3 4 4 4 5 5 5 6 7 8], [2 3 5 1 3 6 6 7 8 9 9 9]);
H = transclosure(G);
assert_isequal(successors(H, 1), [2; 3; 5; 6; 7; 8; 9]);
G = digraph([1 1 2 2 3 4 4 5], [2 4 3 4 5 5 6 6]);
R = full(adjacency(transclosure(G)));
assert_isequal(R, [0 1 1 1 1 1; 0 0 1 1 1 1; 0 0 0 0 1 1; 0 0 0 0 1 1; 0 0 0 0 0 1; 0 0 0 0 0 0]);
C = transclosure(digraph([1 2], [2 1]));
assert_isequal(C.Edges.EndNodes, [1 1; 1 2; 2 1; 2 2]);
H = transreduction(digraph([1 1 1 2 2 2 3 3 3 4 4 4], [2 3 4 1 3 4 1 2 4 1 2 3]));
assert_isequal(H.Edges.EndNodes, [1 2; 2 3; 3 4; 4 1]);
H1 = transreduction(digraph([1 3 4 2], [3 4 2 1]));
assert_isequal(H1.Edges.EndNodes, [1 2; 2 3; 3 4; 4 1]);
G = digraph([1 1 1 1 2 3 3 4], [2 3 4 5 4 4 5 5]);
H = transreduction(G);
assert_isequal(H.Edges.EndNodes, [1 2; 1 3; 2 4; 3 4; 4 5]);
assert_isequal(adjacency(transclosure(H)), adjacency(transclosure(G)));
G = digraph({'a', 'b'}, {'b', 'c'});
assert_isequal(transclosure(G).Nodes.Name, {'a'; 'b'; 'c'});
%=============================================================================
