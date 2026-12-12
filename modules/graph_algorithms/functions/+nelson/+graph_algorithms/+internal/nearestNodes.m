%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [nodeIDs, dist] = nearestNodes(G, directed, s, radius, varargin)
  % Internal: nearest(G, s, d, 'Direction', dir, 'Method', m).
  opts = nelson.graph_algorithms.internal.nameValueOptions(varargin, struct('Direction', 'outgoing', 'Method', 'auto'));
  direction = nelson.graph_algorithms.internal.optionChoice(opts.Direction, 'Direction', {'outgoing', 'incoming'});
  [weights, method] = nelson.graph_algorithms.internal.pathMethod(G, directed, opts.Method, {'unweighted', 'positive', 'mixed'});
  if ~isnumeric(radius) || ~isscalar(radius) || ~isreal(radius) || isnan(radius)
    error('Nelson:graph_algorithms:invalidRadius', _('The distance must be a real numeric scalar.'));
  end
  [src, byName] = nelson.graph_algorithms.internal.resolveNodes(G, s, false);
  if numel(src) ~= 1
    error('Nelson:graph_algorithms:invalidNodeID', _('A single node identifier is expected.'));
  end
  D = nelson.graph_algorithms.internal.shortestTree(G, directed, weights, method, src, strcmp(direction, 'incoming'));
  D = reshape(D, [], 1);
  idx = find(D <= radius & isfinite(D));
  idx(idx == src) = [];
  [~, order] = sortrows([D(idx), idx]);
  nodeIDs = idx(order);
  dist = D(nodeIDs);
  if byName
    nodeIDs = nelson.graph_algorithms.internal.nodeNamesOf(G, nodeIDs, isstring(s));
  end
end
%=============================================================================
