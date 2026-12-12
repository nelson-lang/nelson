%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% maxflow
s = [1 1 2 2 3 4 4 4 5 5];
t = [2 3 3 4 5 3 5 6 4 6];
w = [0.77 0.44 0.67 0.75 0.89 0.90 2 0.76 1 1];
G = digraph(s, t, w);
asserts.isapprox(maxflow(G, 1, 6), 1.21, 1e-12);
%=============================================================================
G = digraph([1 1 2 2 3 3 4], [2 3 3 4 4 5 5], [10 6 15 5 10 3 8]);
[mf, GF] = maxflow(G, 1, 5, 'augmentpath');
asserts.isequal(mf, 11);
asserts.isequal(numedges(GF), 6);
asserts.istrue(isa(GF, 'digraph'));
asserts.istrue(all(GF.Edges.Weight > 0));
% conservation of the flow
EN = GF.Edges.EndNodes;
net = accumarray(EN(:, 1), GF.Edges.Weight, [5 1]) - accumarray(EN(:, 2), GF.Edges.Weight, [5 1]);
asserts.isequal(net, [11; 0; 0; 0; -11]);
[mf2, GF2] = maxflow(G, 1, 5, 'pushrelabel');
asserts.isequal(mf2, 11);
asserts.isequal(maxflow(G, 1, 5, 'searchtrees'), 11);
%=============================================================================
s = [1 1 2 3 3 4 4 5 5];
t = [2 3 3 2 5 5 6 4 6];
w = [0.77 0.44 0.67 0.69 0.73 2 0.78 1 1];
G = digraph(s, t, w);
[mf, ~, cs, ct] = maxflow(G, 1, 6);
asserts.isapprox(mf, 0.73, 1e-12);
asserts.isequal(cs, [1; 2; 3]);
asserts.isequal(ct, [4; 5; 6]);
% antiparallel edges 2 <-> 3 are refused by these algorithms
assert_checkerror('maxflow(digraph([1 2 3 2], [2 3 4 1]), 1, 4, ''augmentpath'')', _('This algorithm does not support a graph with edges in both directions between two nodes.'));
assert_checkerror('maxflow(graph([1 2], [2 3]), 1, 3, ''augmentpath'')', _('The algorithm can be chosen only for a directed graph.'));
%=============================================================================
% undirected graph: flow graph oriented along the flow
G = graph([1 2 1], [2 3 3], [4 6 1]);
[mf, GF, cs, ct] = maxflow(G, 1, 3);
asserts.isequal(mf, 5);
asserts.isequal(GF.Edges.EndNodes, [1 2; 1 3; 2 3]);
asserts.isequal(GF.Edges.Weight, [4; 1; 4]);
asserts.isequal(cs, 1);
asserts.isequal(ct, [2; 3]);
% names
G = digraph({'a' 'a' 'b'}, {'b' 'c' 'c'}, [1 2 3]);
[mf, ~, cs, ct] = maxflow(G, 'a', 'c');
asserts.isequal(mf, 3);
asserts.isequal(cs, {'a'});
asserts.isequal(ct, {'b'; 'c'});
%=============================================================================
% centrality
s = [1 1 2 2 3 3 3 4 5];
t = [2 5 3 4 4 5 6 1 1];
G = digraph(s, t);
pr = centrality(G, 'pagerank');
asserts.isapprox(pr, [0.32098; 0.17057; 0.10657; 0.13678; 0.20078; 0.06432], 1e-4);
% iterations stop when no value changes by more than 'Tolerance' (1e-4)
asserts.isapprox(centrality(G, 'hubs'), [0.24995; 0.24995; 0.49991; 9.1536e-05; 9.1536e-05; 0], 1e-4);
asserts.isapprox(centrality(G, 'authorities'), [7.3237e-05; 0.099993; 0.099993; 0.29998; 0.29998; 0.19999], 1e-4);
asserts.isapprox(centrality(G, 'hubs', 'Tolerance', 1e-12), [0.25; 0.25; 0.5; 0; 0; 0], 1e-9, 1e-9);
asserts.isequal(centrality(G, 'indegree'), [2; 1; 1; 2; 2; 1]);
asserts.isequal(centrality(G, 'outdegree'), [2; 2; 3; 1; 1; 0]);
asserts.isequal(centrality(G, 'outdegree', 'Importance', 1:9), [3; 7; 18; 8; 9; 0]);
%=============================================================================
% closeness and betweenness on a path 1 - 2 - 3 - 4
G = graph([1 2 3], [2 3 4]);
asserts.isequal(centrality(G, 'betweenness'), [0; 2; 2; 0]);
asserts.isapprox(centrality(G, 'closeness'), [1/6; 1/4; 1/4; 1/6], 1e-12);
asserts.isequal(centrality(G, 'degree'), [1; 2; 2; 1]);
asserts.isapprox(centrality(G, 'closeness', 'Cost', [1 1 2]), [1/7; 1/5; 1/5; 1/9], 1e-12);
% two shortest paths between 1 and 4 through 2 and 3
G = graph([1 1 2 3], [2 3 4 4]);
asserts.isequal(centrality(G, 'betweenness'), [0.5; 0.5; 0.5; 0.5]);
D = digraph([1 2 3], [2 3 4]);
asserts.isequal(centrality(D, 'betweenness'), [0; 2; 2; 0]);
asserts.isapprox(centrality(D, 'outcloseness'), [1/6; (2/3)^2/3; (1/3)^2; 0], 1e-12);
asserts.isapprox(centrality(D, 'incloseness'), [0; (1/3)^2; (2/3)^2/3; 1/6], 1e-12);
% eigenvector: symmetric star, components scaled by their share of nodes
G = graph([1 1 1 5], [2 3 4 6]);
C = centrality(G, 'eigenvector');
asserts.isapprox(sum(C), 1, 1e-12);
asserts.isapprox(sum(C(5:6)), 2 / 6, 1e-12);
asserts.isapprox(C(2), C(3), 1e-12);
asserts.istrue(C(1) > C(2));
assert_checkerror('centrality(graph([1 2], [2 3]), ''hubs'')', _('Invalid value for option type.'));
assert_checkerror('centrality(graph([1 2], [2 3]), ''closeness'', ''Importance'', [1 1])', _('The ''Importance'' option is not valid for this centrality type.'));
%=============================================================================
