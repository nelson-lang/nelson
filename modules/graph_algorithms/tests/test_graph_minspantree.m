%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% cube graph
s = [1 1 1 2 5 3 6 4 7 8 8 8];
t = [2 3 4 5 3 6 4 7 2 6 7 5];
w = [100 10 10 10 10 20 10 30 50 10 70 10];
G = graph(s, t, w);
[T, pred] = minspantree(G);
assert_isequal(numedges(T), 7);
assert_isequal(sum(T.Edges.Weight), 90);
assert_isequal(pred(1), 0);
assert_istrue(all(pred(2:end) >= 1));
[T2, pred2] = minspantree(G, 'Method', 'sparse');
assert_isequal(sum(T2.Edges.Weight), 90);
assert_isequal(pred2(1), 0);
%=============================================================================
% forest and root
s = {'a' 'a' 'a' 'b' 'b' 'c' 'e' 'e' 'f' 'f' 'f' 'f' 'g' 'g'};
t = {'b' 'c' 'd' 'c' 'd' 'd' 'f' 'g' 'g' 'h' 'i' 'j' 'i' 'j'};
G = graph(s, t);
[T, pred] = minspantree(G, 'Type', 'forest', 'Root', findnode(G, 'i'));
assert_isequal(numedges(T), numnodes(G) - 2);
assert_isequal(T.Nodes.Name, G.Nodes.Name);
assert_isequal(nnz(pred == 0), 2);
assert_istrue(pred(findnode(G, 'i')) == 0);
[T, pred] = minspantree(G, 'Root', 'a');
assert_isequal(numedges(T), 3);
assert_isequal(sum(isnan(pred)), 6);
%=============================================================================
% Prim and Kruskal agree on the total weight
G = graph([1 1 2 2 3 4 4 5], [2 3 3 4 4 5 6 6], [4 1 2 5 8 3 6 2]);
Tp = minspantree(G);
Tk = minspantree(G, 'Method', 'sparse');
assert_isequal(sum(Tp.Edges.Weight), sum(Tk.Edges.Weight));
assert_isequal(sum(Tp.Edges.Weight), 13);
%=============================================================================
