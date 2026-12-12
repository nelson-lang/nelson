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
mf = maxflow(D, 1, n);
fprintf('maxflow: %.3f s\n', toc());
tic();
[bins, iC] = biconncomp(G);
fprintf('biconncomp: %.3f s\n', toc());
tic();
C = condensation(D);
fprintf('condensation: %.3f s\n', toc());
tic();
pr = centrality(D, 'pagerank');
fprintf('centrality pagerank: %.3f s\n', toc());
tic();
cb = cyclebasis(G);
fprintf('cyclebasis (%d cycles): %.3f s\n', numel(cb), toc());
%=============================================================================
m = 2000;
small = graph(s(keep & s <= m & t <= m), t(keep & s <= m & t <= m));
fprintf('%d nodes, %d edges\n', numnodes(small), numedges(small));
tic();
c = centrality(small, 'betweenness');
fprintf('centrality betweenness: %.3f s\n', toc());
tic();
c = centrality(small, 'closeness');
fprintf('centrality closeness: %.3f s\n', toc());
tic();
p = isomorphism(small, reordernodes(small, randperm(numnodes(small))));
fprintf('isomorphism: %.3f s\n', toc());
tic();
cycles = allcycles(small, 'MaxNumCycles', 10000);
fprintf('allcycles (10000 cycles): %.3f s\n', toc());
%=============================================================================
A = sprand(3000, 3000, 0.002) + speye(3000);
tic();
[p, q, r, s2] = dmperm(A);
fprintf('dmperm 3000x3000: %.3f s\n', toc());
tic();
p = etree(A + A');
fprintf('etree 3000x3000: %.3f s\n', toc());
C = rand(500);
tic();
M = matchpairs(C, 10);
fprintf('matchpairs 500x500: %.3f s\n', toc());
%=============================================================================
