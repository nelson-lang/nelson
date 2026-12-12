%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
G = graph([1 1 2 3], [2 3 3 4]);
asserts.isequal(degree(G), [2; 2; 3; 1]);
asserts.isequal(degree(G, [1 4]), [2; 1]);
asserts.isequal(neighbors(G, 3), [1; 2; 4]);
asserts.isequal(findnode(G, [4 9]), [4; 0]);
asserts.isequal(findedge(G, 2, 3), 3);
asserts.isequal(findedge(G, 3, 2), 3);
asserts.isequal(findedge(G, 1, 4), 0);
asserts.isequal(findedge(G, [1 3], [2 4]), [1; 4]);
[s, t] = findedge(G);
asserts.isequal([s, t], [1 2; 1 3; 2 3; 3 4]);
[s, t] = findedge(G, 2);
asserts.isequal([s, t], [1 3]);
[eid, nid] = outedges(G, 3);
asserts.isequal(eid, [2; 3; 4]);
asserts.isequal(nid, [1; 2; 4]);
%=============================================================================
% self-loop counts twice in the degree
asserts.isequal(degree(graph(1, 1)), 2);
%=============================================================================
% multigraph: all parallel edges
G = graph([1 1 2], [2 2 3]);
[idx, m] = findedge(G, 1, 2);
asserts.isequal(idx, [1; 2]);
asserts.isequal(m, [1; 1]);
asserts.isequal(edgecount(G, 1, 2), 2);
asserts.isequal(edgecount(G, [1 1], [2 3]), [2; 0]);
%=============================================================================
% names
G = graph({'a' 'a'}, {'b' 'c'});
asserts.isequal(neighbors(G, 'a'), {'b'; 'c'});
asserts.isequal(findnode(G, {'c', 'z'}), [3; 0]);
%=============================================================================
% digraph
D = digraph([1 1 2 3], [2 3 3 1]);
asserts.isequal(outdegree(D), [2; 1; 1]);
asserts.isequal(indegree(D), [1; 1; 2]);
asserts.isequal(successors(D, 1), [2; 3]);
asserts.isequal(predecessors(D, 3), [1; 2]);
asserts.isequal(findedge(D, 3, 2), 0);
[eid, nid] = inedges(D, 3);
asserts.isequal(eid, [2; 3]);
asserts.isequal(nid, [1; 2]);
%=============================================================================
