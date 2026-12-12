%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [tree, ind] = bcTreeOf(G)
  % Internal: bctree(G). Nodes of the tree: the biconnected components, then
  % the cut vertices in increasing order.
  EN = G.EndNodesData;
  N = numnodes(G);
  [b, iC, count] = nelson.graph_algorithms.internal.structure('biconncomp', N, EN(:, 1), EN(:, 2), false);
  nc = numel(iC);
  cutNode = zeros(N, 1);
  cutNode(iC) = count + (1:nc);
  ind = zeros(1, N);
  S = zeros(0, 1);
  T = zeros(0, 1);
  for k = 1:count
    members = unique(reshape(EN(b == k, :), [], 1));
    ind(members) = k;
    cuts = members(cutNode(members) > 0);
    S = [S; repmat(k, numel(cuts), 1)];
    T = [T; cutNode(cuts)];
  end
  ind(iC) = cutNode(iC);
  IsComponent = [true(count, 1); false(nc, 1)];
  ComponentIndex = [(1:count).'; zeros(nc, 1)];
  CutVertexIndex = [zeros(count, 1); reshape(iC, [], 1)];
  nodes = table(IsComponent, ComponentIndex, CutVertexIndex);
  tree = graph(S, T, [], nodes);
end
%=============================================================================
