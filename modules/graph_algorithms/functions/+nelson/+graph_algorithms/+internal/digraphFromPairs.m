%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function H = digraphFromPairs(G, S, T, edgeIdx)
  % Internal: digraph with the nodes of G and the edges S(k) -> T(k). When
  % edgeIdx is given, edge k takes the variables of the edge edgeIdx(k) of G.
  S = reshape(S, [], 1);
  T = reshape(T, [], 1);
  N = numnodes(G);
  nodes = G.Nodes;
  if isempty(nodes.Properties.VariableNames)
    nodes = N;
  end
  edges = [];
  if nargin > 3 && istable(G.EdgeData) && ~isempty(G.EdgeData.Properties.VariableNames)
    edges = G.EdgeData(edgeIdx, :);
  end
  H = digraph(S, T, edges, nodes);
end
%=============================================================================
