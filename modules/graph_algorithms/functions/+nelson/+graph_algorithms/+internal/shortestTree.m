%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [D, P, E] = shortestTree(G, directed, weights, method, sources, reverse)
  % Internal: single-source shortest paths from each of sources (rows).
  EN = G.EndNodesData;
  [D, P, E] = nelson.graph_algorithms.internal.shortest(numnodes(G), EN(:, 1), EN(:, 2), directed, weights, method, sources, reverse);
end
%=============================================================================
