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
D1 = digraph([1 1 2 3 3 4 5], [2 3 4 4 5 6 6], [16 13 12 9 14 20 4]);
Gm = graph([1 1 1 2 2], [2 2 3 3 3], [1 2 3 4 5]);
Gl = graph([1 1 2], [1 2 2], [5 1 7]);
Dm = digraph([1 1 2 2 1], [2 2 1 3 2], [5 3 2 1 4]);
Dl = digraph([1 1 2 2], [1 2 2 1], [5 1 7 2]);
%=============================================================================
% degrees have the shape of the node identifiers
asserts.isequal(degree(G1, [1; 5]), [2; 1]);
asserts.isequal(degree(G1, [1 5]), [2 1]);
asserts.isequal(outdegree(D1, [1 2]), [2 1]);
asserts.isequal(indegree(D1, [1; 2]), [0; 1]);
asserts.isequal(degree(G1, [1 2; 3 4]), [2 3; 3 3]);
%=============================================================================
% findedge returns every edge between the pairs of a multigraph
asserts.isequal(findedge(Gm, [1 2], [2 3]), [1; 2; 4; 5]);
asserts.isequal(findedge(Dm, 1, 2), [1; 2; 3]);
asserts.isequal(findedge(Gm, [2 1], [3 2]), [4; 5; 1; 2]);
asserts.isequal(findedge(Gm, 2, 1), [1; 2]);
%=============================================================================
% neighbors, successors and predecessors of the end nodes matrix
asserts.isequal(neighbors(G1, 3), [1; 2; 4]);
asserts.isequal(successors(D1, 3), [4; 5]);
asserts.isequal(predecessors(D1, 4), [2; 3]);
asserts.isequal(neighbors(Gl, 1), [1; 2]);
asserts.isequal(successors(Dl, 2), [1; 2]);
asserts.isequal(predecessors(Dl, 1), [1; 2]);
asserts.isequal(neighbors(graph([], [], [], 3), 2), zeros(0, 1));
%=============================================================================
% multigraphs
asserts.isfalse(ismultigraph(G1));
asserts.istrue(ismultigraph(Gm));
asserts.istrue(ismultigraph(Dm));
asserts.isfalse(ismultigraph(Dl));
asserts.isfalse(ismultigraph(graph()));
%=============================================================================
% adjacency: a weighted adjacency matrix needs a graph without multiple edges
asserts.isequal(full(adjacency(Gm)), [0 1 1; 1 0 1; 1 1 0]);
asserts.isequal(full(adjacency(Gl)), [1 1; 1 1]);
asserts.isequal(full(adjacency(Gl, 'weighted')), [5 1; 1 7]);
asserts.isequal(full(adjacency(Gl, [1 2 3])), [1 2; 2 3]);
asserts.isequal(full(adjacency(Dm)), [0 1 0; 1 0 1; 0 0 0]);
asserts.isequal(full(adjacency(Dl, 'weighted')), [5 1; 2 7]);
msg = _('A weighted adjacency matrix needs a graph without multiple edges: call simplify first.');
asserts.checkerror('adjacency(Gm, ''weighted'')', msg);
asserts.checkerror('adjacency(Dm, ''weighted'')', msg);
asserts.checkerror('adjacency(Gm, [1 2 3 4 5])', msg);
%=============================================================================
% laplacian
L = laplacian(graph([1 2], [2 3], [], 4));
asserts.isequal(full(L), [1 -1 0 0; -1 2 -1 0; 0 -1 1 0; 0 0 0 0]);
asserts.checkerror('laplacian(Gm)', _('The Laplacian matrix needs a graph without multiple edges.'));
%=============================================================================
