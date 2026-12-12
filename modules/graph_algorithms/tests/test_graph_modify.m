%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
G = graph([1 2], [2 3]);
G = addedge(G, 3, 4);
asserts.isequal(numnodes(G), 4);
asserts.isequal(G.Edges.EndNodes, [1 2; 2 3; 3 4]);
G = addedge(G, [1 1], [3 4]);
asserts.isequal(G.Edges.EndNodes, [1 2; 1 3; 1 4; 2 3; 3 4]);
%=============================================================================
% weights follow the edges
G = graph([1 2], [2 3], [5 6]);
G = addedge(G, 1, 3, 7);
asserts.isequal(G.Edges.EndNodes, [1 2; 1 3; 2 3]);
asserts.isequal(G.Edges.Weight, [5; 7; 6]);
asserts.checkerror('addedge(graph([1 2], [2 3]), 1, 3, 7)', _('Weights cannot be added: the graph has no Weight variable.'));
%=============================================================================
% names: new nodes are created
G = graph({'a'}, {'b'});
G = addedge(G, 'b', 'c');
asserts.isequal(G.Nodes.Name, {'a'; 'b'; 'c'});
asserts.isequal(G.Edges.EndNodes, {'a', 'b'; 'b', 'c'});
%=============================================================================
% addnode
G = graph([1 2], [2 3]);
G = addnode(G, 2);
asserts.isequal(numnodes(G), 5);
G = graph({'a'}, {'b'});
G = addnode(G, {'c', 'd'});
asserts.isequal(G.Nodes.Name, {'a'; 'b'; 'c'; 'd'});
asserts.checkerror('addnode(G, ''a'')', _('Node names must be nonempty and unique.'));
%=============================================================================
% rmedge
G = graph([1 1 2 2], [2 2 3 4]);
H = rmedge(G, 1, 2);
asserts.isequal(H.Edges.EndNodes, [2 3; 2 4]);
H = rmedge(G, [1 4]);
asserts.isequal(H.Edges.EndNodes, [1 2; 2 3]);
%=============================================================================
% rmnode renumbers the remaining nodes
G = graph([1 2 3], [2 3 4], [10 20 30]);
H = rmnode(G, 2);
asserts.isequal(numnodes(H), 3);
asserts.isequal(H.Edges.EndNodes, [2 3]);
asserts.isequal(H.Edges.Weight, 30);
G = graph({'a' 'b' 'c'}, {'b' 'c' 'a'});
H = rmnode(G, 'b');
asserts.isequal(H.Nodes.Name, {'a'; 'c'});
asserts.isequal(H.Edges.EndNodes, {'a', 'c'});
%=============================================================================
% flipedge
D = digraph([1 2], [2 3], [5 6]);
D = flipedge(D, 1);
asserts.isequal(D.Edges.EndNodes, [2 1; 2 3]);
asserts.isequal(D.Edges.Weight, [5; 6]);
D = flipedge(D);
asserts.isequal(D.Edges.EndNodes, [1 2; 3 2]);
%=============================================================================
% reordernodes
G = graph([1 2], [2 3], [5 6]);
[H, idx] = reordernodes(G, [3 2 1]);
asserts.isequal(H.Edges.EndNodes, [1 2; 2 3]);
asserts.isequal(H.Edges.Weight, [6; 5]);
asserts.isequal(idx, [2; 1]);
%=============================================================================
