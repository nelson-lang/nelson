%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% reference example: edge list
s = [1 1 1 2 2 3 3 4 5 5 6 7];
t = [2 4 8 3 7 4 6 5 6 8 7 8];
G = graph(s, t);
asserts.isequal(class(G), 'graph');
asserts.isequal(numnodes(G), 8);
asserts.isequal(numedges(G), 12);
asserts.isequal(size(G.Edges), [12 1]);
asserts.isequal(size(G.Nodes), [8 0]);
asserts.isequal(G.Edges.EndNodes(1:3, :), [1 2; 1 4; 1 8]);
%=============================================================================
% adjacency matrix, weighted
A = ones(4) - diag([1 1 1 1]);
G = graph(A);
asserts.isequal(G.Edges.EndNodes, [1 2; 1 3; 1 4; 2 3; 2 4; 3 4]);
asserts.isequal(G.Edges.Weight, ones(6, 1));
asserts.isequal(size(G.Edges), [6 2]);
%=============================================================================
% logical adjacency matrix: no weights
G = graph(A ~= 0);
asserts.isequal(size(G.Edges), [6 1]);
%=============================================================================
% upper triangle, names, self-loops omitted
A = triu(magic(4));
names = {'alpha' 'beta' 'gamma' 'delta'};
G = graph(A, names, 'upper', 'omitselfloops');
asserts.isequal(G.Edges.Weight, [2; 3; 13; 10; 8; 12]);
asserts.isequal(G.Nodes.Name, names');
asserts.isequal(G.Edges.EndNodes(1, :), {'alpha', 'beta'});
%=============================================================================
% lower triangle
G = graph(tril(magic(4)), 'lower');
asserts.isequal(G.Edges.EndNodes(1, :), [1 1]);
asserts.isequal(numedges(G), 10);
%=============================================================================
asserts.checkerror('graph([1 2; 3 4])', _('Adjacency matrix must be symmetric.'));
%=============================================================================
% number of nodes
G = graph([1 2], [2 3], [], 5);
asserts.isequal(numnodes(G), 5);
asserts.isequal(numedges(G), 2);
asserts.isequal(size(G.Edges), [2 1]);
%=============================================================================
% weights
G = graph([1 2], [2 3], [100 200]);
asserts.isequal(G.Edges.Weight, [100; 200]);
G = graph([1 2], [2 3], 7);
asserts.isequal(G.Edges.Weight, [7; 7]);
%=============================================================================
% undirected edges are oriented, sorted; parallel edges keep their order
G = graph([3 1 2 2], [1 2 3 1], [1 2 3 4]);
asserts.isequal(G.Edges.EndNodes, [1 2; 1 2; 1 3; 2 3]);
asserts.isequal(G.Edges.Weight, [2; 4; 1; 3]);
%=============================================================================
% scalar expansion
G = graph(1, [2 3 4]);
asserts.isequal(G.Edges.EndNodes, [1 2; 1 3; 1 4]);
%=============================================================================
% node names in s and t
G = graph({'Boston' 'New York' 'Washington D.C.'}, {'New York' 'New Jersey' 'Pittsburgh'});
asserts.isequal(numnodes(G), 5);
asserts.isequal(numedges(G), 3);
% names are numbered in order of first appearance in s(1), t(1), s(2), t(2), ...
asserts.isequal(G.Nodes.Name, {'Boston'; 'New York'; 'New Jersey'; 'Washington D.C.'; 'Pittsburgh'});
G = graph({'a' 'a' 'b'}, {'c' 'd' 'c'});
asserts.isequal(G.Nodes.Name, {'a'; 'c'; 'd'; 'b'});
G = graph(["a" "b"], ["b" "c"]);
asserts.isequal(G.Nodes.Name, {'a'; 'b'; 'c'});
asserts.isequal(G.Edges.EndNodes, {'a', 'b'; 'b', 'c'});
%=============================================================================
% numeric end nodes with node names
G = graph([1 2], [2 3], [], {'x' 'y' 'z'});
asserts.isequal(G.Edges.EndNodes, {'x', 'y'; 'y', 'z'});
asserts.checkerror('graph([1 2], [2 3], [], {''x'' ''x'' ''z''})', _('Node names must be nonempty and unique.'));
%=============================================================================
% omitselfloops
G = graph([1 2 2], [1 2 3], 'omitselfloops');
asserts.isequal(G.Edges.EndNodes, [2 3]);
asserts.isequal(numnodes(G), 3);
%=============================================================================
% tables
EdgeTable = table([1 2; 2 3; 3 1], [10; 20; 30], {'a'; 'b'; 'c'}, 'VariableNames', {'EndNodes', 'Weight', 'Code'});
G = graph(EdgeTable);
asserts.isequal(G.Edges.EndNodes, [1 2; 1 3; 2 3]);
asserts.isequal(G.Edges.Weight, [10; 30; 20]);
asserts.isequal(G.Edges.Code, {'a'; 'c'; 'b'});
NodeTable = table({'n1'; 'n2'; 'n3'; 'n4'}, [1; 2; 3; 4], 'VariableNames', {'Name', 'Size'});
G = graph(EdgeTable, NodeTable);
asserts.isequal(numnodes(G), 4);
asserts.isequal(G.Nodes.Size, [1; 2; 3; 4]);
G = graph([1 2], [2 3], table([5; 6], 'VariableNames', {'Power'}));
asserts.isequal(G.Edges.Power, [5; 6]);
%=============================================================================
% empty graph
G = graph();
asserts.isequal(numnodes(G), 0);
asserts.isequal(numedges(G), 0);
asserts.isequal(size(G.Edges), [0 1]);
asserts.isequal(size(G.Nodes), [0 0]);
%=============================================================================
asserts.checkerror('graph([1 0], [1 2])', _('Source and target nodes must be positive integers or node names.'));
asserts.checkerror('graph([1 2], [1 2 3])', _('Source and target node vectors must have the same number of elements.'));
asserts.checkerror('graph([1 2], [2 3], [1 2 3])', _('Weights must be a scalar or have one element per edge.'));
asserts.checkerror('graph([1 4], [2 3], [], 3)', _('Node indices must not exceed the number of nodes.'));
%=============================================================================
