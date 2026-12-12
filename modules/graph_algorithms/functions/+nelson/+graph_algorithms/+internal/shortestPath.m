%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [P, d, edgepath] = shortestPath(G, directed, s, t, varargin)
  % Internal: shortestpath(G, s, t, 'Method', m).
  opts = nelson.graph_algorithms.internal.nameValueOptions(varargin, struct('Method', 'auto'));
  [weights, method] = nelson.graph_algorithms.internal.pathMethod(G, directed, opts.Method, {'unweighted', 'positive', 'mixed', 'acyclic'});
  [src, byNameS] = nelson.graph_algorithms.internal.resolveNodes(G, s, false);
  [dst, byNameT] = nelson.graph_algorithms.internal.resolveNodes(G, t, false);
  if numel(src) ~= 1 || numel(dst) ~= 1
    error('Nelson:graph_algorithms:invalidNodeID', _('A single node identifier is expected.'));
  end
  [D, Pr, Er] = nelson.graph_algorithms.internal.shortestTree(G, directed, weights, method, src, false);
  d = D(dst);
  if isinf(d)
    P = [];
    edgepath = [];
  else
    [P, edgepath] = walkBack(Pr, Er, src, dst);
  end
  if byNameS && byNameT
    if isempty(P)
      P = {};
    else
      P = nelson.graph_algorithms.internal.nodeNamesOf(G, P, isstring(s) || isstring(t));
    end
  end
end
%=============================================================================
function [P, edgepath] = walkBack(Pr, Er, src, dst)
  % path from src to dst through the parent arrays
  P = dst;
  edgepath = zeros(1, 0);
  v = dst;
  while v ~= src
    edgepath = [Er(v), edgepath];
    v = Pr(v);
    P = [v, P];
  end
end
%=============================================================================
