%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
G = graph([1 1 1 2 2], [2 2 1 3 3], [1 4 9 2 3]);
[H, eind, ecount] = simplify(G);
asserts.isequal(H.Edges.EndNodes, [1 2; 2 3]);
asserts.isequal(H.Edges.Weight, [1; 2]);
asserts.isequal(ecount, [2; 2]);
asserts.isequal(eind, [0; 1; 1; 2; 2]);
H = simplify(G, 'sum');
asserts.isequal(H.Edges.Weight, [5; 5]);
H = simplify(G, 'max', 'keepselfloops');
asserts.isequal(H.Edges.EndNodes, [1 1; 1 2; 2 3]);
asserts.isequal(H.Edges.Weight, [9; 4; 3]);
H = simplify(G, 'mean');
asserts.isequal(H.Edges.Weight, [2.5; 2.5]);
%=============================================================================
G = graph([1 2 3 4], [2 3 4 1], [1 2 3 4]);
H = subgraph(G, [2 3 4]);
asserts.isequal(numnodes(H), 3);
asserts.isequal(H.Edges.EndNodes, [1 2; 2 3]);
asserts.isequal(H.Edges.Weight, [2; 3]);
H = subgraph(G, logical([1 1 0 0]));
asserts.isequal(H.Edges.EndNodes, [1 2]);
G = graph({'a' 'b'}, {'b' 'c'});
H = subgraph(G, {'b', 'c'});
asserts.isequal(H.Nodes.Name, {'b'; 'c'});
%=============================================================================
