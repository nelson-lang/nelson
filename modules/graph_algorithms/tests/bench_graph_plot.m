%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
n = 5000;
s = [1:n - 1, mod((1:3 * n) * 7919, n) + 1];
t = [2:n, mod((1:3 * n) * 104729, n) + 1];
keep = s ~= t;
G = digraph(s(keep), t(keep));
f = figure();
tic();
h = plot(G, 'Layout', 'force');
drawnow();
fprintf('plot of %d nodes and %d edges: %.3f s\n', numnodes(G), numedges(G), toc());
tic();
highlight(h, 1:100, 'NodeColor', 'r');
drawnow();
fprintf('highlight of 100 nodes: %.3f s\n', toc());
close(f);
%=============================================================================
