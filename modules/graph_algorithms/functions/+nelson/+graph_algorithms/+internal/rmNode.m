%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [EndNodesData, EdgeData, NodeData, N] = rmNode(EndNodesData, EdgeData, NodeData, N, nodeIDs)
  % Internal: remove nodes and their incident edges; remaining nodes are renumbered.
  % Identifiers of nodes that are not in the graph are ignored.
  ids = nelson.graph_algorithms.internal.findNode(NodeData, N, nodeIDs);
  ids = ids(ids > 0);
  keepNode = true(N, 1);
  keepNode(ids) = false;
  newIndex = cumsum(keepNode);
  keepEdge = keepNode(EndNodesData(:, 1)) & keepNode(EndNodesData(:, 2));
  EndNodesData = EndNodesData(keepEdge, :);
  EndNodesData = reshape(newIndex(EndNodesData), size(EndNodesData));
  EdgeData = EdgeData(keepEdge, :);
  NodeData = NodeData(keepNode, :);
  N = sum(keepNode);
end
%=============================================================================
