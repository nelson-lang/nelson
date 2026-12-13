%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
n = 5000;
s = [1:n - 1, mod((1:3 * n) * 7919, n) + 1];
t = [2:n, mod((1:3 * n) * 104729, n) + 1];
keep = s ~= t;
G = graph(s(keep), t(keep));
methods = {'circle', 'subspace', 'force'};
for k = 1:numel(methods)
  tic();
  P = layoutcoords(G, methods{k});
  fprintf('%s layout, %d nodes, %d edges: %.3f s\n', methods{k}, numnodes(G), numedges(G), toc());
end
% an undirected graph is oriented along a depth-first search: this one gets a layer per node
% and each chord a long edge through about a third of the layers, so a smaller size
m = 500;
s = [1:m - 1, mod((1:3 * m) * 7919, m) + 1];
t = [2:m, mod((1:3 * m) * 104729, m) + 1];
keep = s ~= t;
G = graph(s(keep), t(keep));
tic();
P = layoutcoords(G, 'layered');
fprintf('layered layout, %d nodes, %d edges: %.3f s\n', numnodes(G), numedges(G), toc());
% two wide layers: crossing reduction on many edges
w = 2000;
s = mod((1:20 * w) * 7919, w) + 1;
t = w + mod((1:20 * w) * 104729, w) + 1;
D = digraph(s, t);
tic();
P = layoutcoords(D, 'layered');
fprintf('layered layout, two layers of %d nodes, %d edges: %.3f s\n', w, numedges(D), toc());
D = digraph(1:n - 1, 2:n);
tic();
P = layoutcoords(D, 'layered');
fprintf('layered layout of a %d-node path: %.3f s\n', n, toc());
%=============================================================================
