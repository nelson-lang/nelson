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
k = (1:5 * n)';
s = mod(k * 7919, n) + 1;
t = mod(k * 104729 + 13, n) + 1;
w = mod(k * 31, 97) + 1;
G = graph(s, t, w);
D = digraph(s, t, w);
fprintf('%d nodes, %d edges\n', numnodes(G), numedges(G));
tic();
for v = 1:1000
  nb = neighbors(G, v);
end
fprintf('neighbors of 1000 nodes: %.3f s\n', toc());
tic();
for v = 1:1000
  nb = successors(D, v);
end
fprintf('successors of 1000 nodes: %.3f s\n', toc());
tic();
d = degree(G);
fprintf('degree: %.3f s\n', toc());
tic();
tf = ismultigraph(G);
fprintf('ismultigraph: %.3f s\n', toc());
tic();
idx = findedge(G, s(1:1000), t(1:1000));
fprintf('findedge of 1000 pairs: %.3f s\n', toc());
tic();
TR = shortestpathtree(G, 1);
fprintf('shortestpathtree: %.3f s\n', toc());
tic();
nodes = nearest(G, 1, 20);
fprintf('nearest: %.3f s\n', toc());
tic();
H = graph();
for v = 1:1000
  H = addedge(H, v, v + 1);
end
fprintf('addedge, one edge at a time (1000 edges): %.3f s\n', toc());
tic();
H = graph();
for v = 1:1000
  H = addnode(H, 1);
end
fprintf('addnode, one node at a time (1000 nodes): %.3f s\n', toc());
%=============================================================================
