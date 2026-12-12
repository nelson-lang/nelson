%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
n = 100000;
s = [1:n - 1, mod((1:4 * n) * 7919, n) + 1];
t = [2:n, mod((1:4 * n) * 104729, n) + 1];
keep = s ~= t;
w = mod((1:nnz(keep)) * 31, 97)' + 1;
G = graph(s(keep), t(keep), w);
D = digraph(s(keep), t(keep), w);
fprintf('%d nodes, %d edges\n', numnodes(G), numedges(G));
tic();
v = bfsearch(G, 1);
fprintf('bfsearch: %.3f s\n', toc());
tic();
v = dfsearch(G, 1);
fprintf('dfsearch: %.3f s\n', toc());
tic();
T = bfsearch(G, 1, 'allevents');
fprintf('bfsearch, all events: %.3f s\n', toc());
tic();
[P, d] = shortestpath(G, 1, n);
fprintf('shortestpath (positive): %.3f s\n', toc());
tic();
[P, d] = shortestpath(G, 1, n, 'Method', 'unweighted');
fprintf('shortestpath (unweighted): %.3f s\n', toc());
tic();
d = distances(G, 1:10);
fprintf('distances from 10 sources: %.3f s\n', toc());
tic();
bins = conncomp(D);
fprintf('conncomp (strong): %.3f s\n', toc());
tic();
bins = conncomp(D, 'Type', 'weak');
fprintf('conncomp (weak): %.3f s\n', toc());
tic();
T = minspantree(G);
fprintf('minspantree (dense): %.3f s\n', toc());
tic();
T = minspantree(G, 'Method', 'sparse');
fprintf('minspantree (sparse): %.3f s\n', toc());
A = digraph(1:n - 1, 2:n);
tic();
o = toposort(A);
fprintf('toposort of a %d-node path: %.3f s\n', n, toc());
m = 2000;
tic();
H = transclosure(digraph(1:m - 1, 2:m));
fprintf('transclosure of a %d-node path: %.3f s\n', m, toc());
%=============================================================================
