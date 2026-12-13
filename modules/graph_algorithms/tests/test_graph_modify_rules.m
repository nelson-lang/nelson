%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
G1 = graph([1 1 2 2 3 4], [2 3 3 4 4 5], [2 4 1 7 3 1]);
Gn = graph({'a', 'a', 'b', 'c'}, {'b', 'c', 'c', 'd'}, [1 2 3 4]);
D1 = digraph([1 1 2 3 3 4 5], [2 3 4 4 5 6 6], [16 13 12 9 14 20 4]);
Dm = digraph([1 1 2 2 1], [2 2 1 3 2], [5 3 2 1 4]);
%=============================================================================
% addedge: weights
H = addedge(G1, 1, 2, table(9, 'VariableNames', {'Weight'}));
asserts.isequal(H.Edges.Weight, [2; 9; 4; 1; 7; 3; 1]);
H = addedge(G1, 1, 2, single(5));
asserts.isequal(class(H.Edges.Weight), 'double');
asserts.isequal(H.Edges.Weight, [2; 5; 4; 1; 7; 3; 1]);
H = addedge(G1, [1 2], [3 4], [5; 6]);
asserts.isequal(H.Edges.EndNodes, [1 2; 1 3; 1 3; 2 3; 2 4; 2 4; 3 4; 4 5]);
asserts.isequal(H.Edges.Weight, [2; 4; 5; 1; 7; 6; 3; 1]);
asserts.checkerror('addedge(G1, 1, 2, [])', _('Weights must be a scalar or have one element per edge.'));
%=============================================================================
% addedge: an empty graph takes the weights of its first edges
H = addedge(graph(), 1, 2, 3);
asserts.isequal(H.Edges.Properties.VariableNames, {'EndNodes', 'Weight'});
asserts.isequal(H.Edges.Weight, 3);
H = addedge(graph(zeros(2)), 1, 2, 3);
asserts.isequal(H.Edges.Weight, 3);
asserts.checkerror('addedge(graph(zeros(2)), 1, 2)', ...
  _('Weights of the new edges are required: the graph has a Weight variable.'));
H = addedge(graph(), table([1 2], 'VariableNames', {'EndNodes'}));
asserts.isequal(H.Edges.EndNodes, [1 2]);
asserts.isequal(numnodes(H), 2);
H = addedge(graph(), 'a', 'b');
asserts.isequal(H.Nodes.Name, {'a'; 'b'});
%=============================================================================
% addedge: other edge variables get their default value
G = graph([1 2], [2 3]);
G.Edges.Code = [7; 8];
H = addedge(G, 1, 3);
asserts.isequal(H.Edges.Code, [7; 0; 8]);
G = graph([1 2], [2 3], [1 2]);
G.Edges.Code = [7; 8];
H = addedge(G, 1, 3, 5);
asserts.isequal(H.Edges.Weight, [1; 5; 2]);
asserts.isequal(H.Edges.Code, [7; 0; 8]);
%=============================================================================
% addedge: new nodes of a graph with names get default names
H = addedge(Gn, 5, 6, 1);
asserts.isequal(H.Nodes.Name, {'a'; 'b'; 'c'; 'd'; 'Node5'; 'Node6'});
asserts.isequal(H.Edges.EndNodes(end, :), {'Node5', 'Node6'});
%=============================================================================
% addnode
H = addnode(graph(), 2);
asserts.isequal(numnodes(H), 2);
asserts.isequal(size(H.Nodes), [2 0]);
H = addnode(G1, 0);
asserts.isequal(numnodes(H), 5);
H = addnode(graph(), {});
asserts.isequal(numnodes(H), 0);
asserts.isequal(H.Nodes.Properties.VariableNames, {'Name'});
G = G1;
G.Nodes.Pop = (1:5)';
H = addnode(G, 2);
asserts.isequal(H.Nodes.Pop, [1; 2; 3; 4; 5; 0; 0]);
H = addnode(G, table(9, 'VariableNames', {'Pop'}));
asserts.isequal(H.Nodes.Pop, [1; 2; 3; 4; 5; 9]);
H = addnode(Gn, 2);
asserts.isequal(H.Nodes.Name, {'a'; 'b'; 'c'; 'd'; 'Node5'; 'Node6'});
asserts.checkerror('addnode(addnode(Gn, {''Node6''}), 2)', ...
  _('A default name of the new nodes is already a node name: give the new nodes unique names.'));
%=============================================================================
% rmnode: unknown nodes are ignored, invalid identifiers are errors
H = rmnode(G1, [2 9]);
asserts.isequal(H.Edges.EndNodes, [1 2; 2 3; 3 4]);
asserts.isequal(H.Edges.Weight, [4; 3; 1]);
H = rmnode(G1, [2 2]);
asserts.isequal(numnodes(H), 4);
H = rmnode(Gn, {'a', 'zz'});
asserts.isequal(H.Nodes.Name, {'b'; 'c'; 'd'});
asserts.checkerror('rmnode(G1, 0)', _('Node indices must be positive integers.'));
asserts.checkerror('rmnode(G1, 2.5)', _('Node indices must be positive integers.'));
asserts.checkerror('rmnode(G1, ''a'')', _('Node names cannot be used: the graph nodes have no names.'));
%=============================================================================
% flipedge
H = flipedge(D1, [1 1]);
asserts.isequal(H.Edges.EndNodes, [1 3; 2 1; 2 4; 3 4; 3 5; 4 6; 5 6]);
asserts.isequal(H.Edges.Weight, [13; 16; 12; 9; 14; 20; 4]);
H = flipedge(Dm, 1, 2);
asserts.isequal(H.Edges.EndNodes, [2 1; 2 1; 2 1; 2 1; 2 3]);
asserts.isequal(H.Edges.Weight, [5; 3; 4; 2; 1]);
H = flipedge(D1, [1 2], [2 4]);
asserts.isequal(H.Edges.EndNodes, [1 3; 2 1; 3 4; 3 5; 4 2; 4 6; 5 6]);
asserts.checkerror('flipedge(D1, 9)', ...
  _('Edge indices must be positive integers not greater than the number of edges.'));
asserts.checkerror('flipedge(D1, [1 2], [2 1])', _('Every (source, target) pair must be an edge of the graph.'));
%=============================================================================
